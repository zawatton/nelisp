;;; emacs-cc-emacs-module-1.el --- dynamic modules (emacs-module.c) -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; GNU's dynamic module interface (src/emacs-module.c, src/module-env-*.h of
;; GNU Emacs 31.1) for the dynamically linked x86-64 Linux runtime.
;;
;; A module is C code: it reads a table of function pointers (`emacs_env')
;; and calls through it with the C calling convention.  Each table entry
;; points at a small stub, written into an executable page by
;; `nelisp-module--make-stubs'.  A stub saves the argument registers in a
;; FRAME on the C stack and calls the one native entry
;; (lisp/nelisp-cc-module-callback.el), which runs
;; `nelisp-module--callback' with the frame's address.  The Lisp function
;; of the entry reads its arguments from the frame and writes the results
;; back.  All of the interface's behaviour is therefore Lisp.
;;
;; Garbage collection.  The collector compacts, so no address of a Lisp
;; object is ever given to a module.  An `emacs_value' is a number that
;; names a slot: (environment serial, index).  The slot is in the vector of
;; the environment's Lisp record, or, for global references (serial 0), in
;; `nelisp-module--globals'.  Both are ordinary Lisp data that is reachable
;; while the environment or the reference lives, so the objects stay alive,
;; and the collector can move them because it updates those slots as it does
;; any other.  Serial numbers are not reused (until 2^26 environments later),
;; which is what --module-assertions needs to recognize dead values.

;;; Code:

(require 'emacs-cc-module-predicates-1)

(declare-function emacs-cc-pipe-process-1--open-channel "emacs-cc-pipe-process-1")
(declare-function nelisp-native-load--symbol-addr "nelisp-native-load")
(declare-function nelisp--native-env "ext:runtime")
(declare-function nl-ffi-call "ext:runtime")
(declare-function ptr-call "ext:runtime")
(declare-function ptr-call-typed "ext:runtime")
(declare-function ptr-read-bytes "ext:runtime")
(declare-function ptr-read-u32 "ext:runtime")
(declare-function ptr-read-u8 "ext:runtime")
(declare-function ptr-write-bytes "ext:runtime")
(declare-function ptr-write-u32 "ext:runtime")
(declare-function ptr-write-u64 "ext:runtime")
(declare-function ptr-write-u8 "ext:runtime")
(declare-function syscall-direct "ext:runtime")

(defvar nelisp-module--entries)
(defvar nelisp-module--assertions nil
  "Non-nil if Emacs was started with -module-assertions.")
(defvar nelisp-module--in-gc nil
  "Non-nil while finalizers run, which GNU does inside the collector.")
(defvar nelisp-module--state nil
  "Vector of addresses of the stub page, or nil before the first module.
Slots: process id, thunk, control word, float-to-bits, bits-to-float,
fast exit check, address of the first environment stub.")
(defvar nelisp-module--blocks nil
  "Addresses of free environment blocks.")
(defvar nelisp-module--serial 0
  "Serial number of the last environment.")
(defvar nelisp-module--envs (make-hash-table :test 'eql)
  "Map serial numbers and block addresses of live environments to records.")
(defvar nelisp-module--runtimes nil
  "Live runtime structures, as a list of (ADDRESS . ENVIRONMENT).")
(defvar nelisp-module--global-keys (make-hash-table :test 'eq)
  "Map an object to the index of its global reference.")
(defvar nelisp-module--globals (make-hash-table :test 'eql)
  "Map the index of a global reference to a vector [OBJECT REFCOUNT].")
(defvar nelisp-module--global-index 0)
(defvar nelisp-module--id 0
  "Number of the last module function or user pointer.")
(dolist (entry '((module-load-failed (error) "Module load failed")
                 (module-open-failed (module-load-failed error)
                                     "Module could not be opened")
                 (module-not-gpl-compatible (module-load-failed error)
                                            "Module is not GPL compatible")
                 (missing-module-init-function
                  (module-load-failed error)
                  "Module does not export an initialization function")
                 (module-init-failed (module-load-failed error)
                                     "Module initialization failed")
                 (module-out-of-memory (error) "Module out of memory")
                 (invalid-arity (error) "Invalid function arity")
                 (memory-buffer-too-small (error) "Memory buffer too small")))
  (put (car entry) 'error-conditions (cons (car entry) (nth 1 entry)))
  (put (car entry) 'error-message (nth 2 entry)))

;;;; Memory

(defun nelisp-module--memory-full ()
  "Signal that memory is exhausted, as alloc.c does."
  (signal 'error (or (cdr memory-signal-data)
                     '("Memory exhausted--use M-x save-some-buffers then exit and restart Emacs"))))

(defun nelisp-module--read-word (address)
  "Return the unsigned 64-bit word at ADDRESS."
  (logior (ptr-read-u32 address 0) (ash (ptr-read-u32 address 4) 32)))

(defun nelisp-module--read-signed (address)
  "Return the signed 64-bit word at ADDRESS."
  (let ((high (ptr-read-u32 address 4)))
    (logior (ptr-read-u32 address 0)
            (ash (if (< high #x80000000) high (- high #x100000000)) 32))))

(defun nelisp-module--read-int (address)
  "Return the C int at ADDRESS."
  (let ((value (ptr-read-u32 address 0)))
    (if (< value #x80000000) value (- value #x100000000))))

(defun nelisp-module--write-word (address value)
  "Store the low 64 bits of the integer VALUE at ADDRESS."
  (ptr-write-u32 address 0 (logand value #xffffffff))
  (ptr-write-u32 address 4 (logand (ash value -32) #xffffffff)))

(defun nelisp-module--write-bytes (address bytes)
  "Store the unibyte string BYTES at ADDRESS."
  (ptr-write-bytes address bytes))

(defun nelisp-module--read-bytes (address length)
  "Return LENGTH bytes at ADDRESS as a unibyte string."
  (if (= length 0) (string-to-unibyte "") (ptr-read-bytes address length)))

(defun nelisp-module--read-cstring (address)
  "Return the bytes of the NUL-terminated string at ADDRESS."
  (let ((length 0))
    (while (/= (ptr-read-u8 address length) 0) (setq length (1+ length)))
    (nelisp-module--read-bytes address length)))

(defun nelisp-module--windows-p ()
  "Return non-nil on Windows, after loading what modules need there."
  (and (eq system-type 'windows-nt)
       (require 'emacs-cc-emacs-module-w32)))

(defun nelisp-module--unmap (address length)
  (if (nelisp-module--windows-p)
      (nelisp-module-w32--unmap address)
    (syscall-direct 11 address length 0 0 0 0)))

(defun nelisp-module--thread-id ()
  (if (nelisp-module--windows-p)
      (nelisp-module-w32--thread-id #'nelisp-module--with-cstring)
    (syscall-direct 186 0 0 0 0 0 0)))

(defun nelisp-module--map (length protection)
  "Return the address of LENGTH fresh bytes with PROTECTION (mmap's)."
  (let ((address (if (nelisp-module--windows-p)
                     (nelisp-module-w32--map length)
                   (syscall-direct 9 0 length protection 34 -1 0))))
    (when (< -4096 address 1) (nelisp-module--memory-full))
    address))

;;;; Machine code

(defconst nelisp-module--env-size 320
  "Size of `struct emacs_env_31': two words and 38 function pointers.")
(defconst nelisp-module--block-size 1024
  "Size of the memory of one environment.
0 is the public structure; 384 the private part: serial number and pending
exit; 400 the call record of `nelisp-module--call': function, four
arguments, result; 448 up to the end the module function's arguments.")
(defconst nelisp-module--block-args 72)

(defun nelisp-module--word-bytes (value)
  "Return the eight bytes of VALUE, lowest first."
  (let (bytes)
    (dotimes (i 8) (push (logand (ash value (* -8 i)) 255) bytes))
    (nreverse bytes)))

(defun nelisp-module--common-code (entry control)
  "Return the shared body of the stubs as a list of bytes.
ENTRY is the native entry.  CONTROL is the address of three words: the
entry's failures, the evaluator context of the running thread, and that
thread's system id; see `nelisp-module--thread-switched'.  The frame has
the six integer argument registers, xmm0, the entry's number, and the
values for rax, rdx and xmm0."
  (append
   '(#x55 #x48 #x89 #xe5                ; push rbp; mov rbp,rsp
     #x53 #x41 #x54 #x41 #x55 #x41 #x56 #x41 #x57 ; push rbx,r12-r15
     #x48 #x83 #xec #x68                ; sub rsp,104
     #x48 #x89 #x3c #x24                ; mov [rsp],rdi
     #x48 #x89 #x74 #x24 #x08           ; mov [rsp+8],rsi
     #x48 #x89 #x54 #x24 #x10           ; mov [rsp+16],rdx
     #x48 #x89 #x4c #x24 #x18           ; mov [rsp+24],rcx
     #x4c #x89 #x44 #x24 #x20           ; mov [rsp+32],r8
     #x4c #x89 #x4c #x24 #x28           ; mov [rsp+40],r9
     #x66 #x0f #xd6 #x44 #x24 #x30      ; movq [rsp+48],xmm0
     #x48 #x89 #x44 #x24 #x38           ; mov [rsp+56],rax
     #x31 #xc0                          ; xor eax,eax
     #x48 #x89 #x44 #x24 #x40           ; mov [rsp+64],rax
     #x48 #x89 #x44 #x24 #x48           ; mov [rsp+72],rax
     #x48 #x89 #x44 #x24 #x50           ; mov [rsp+80],rax
     #x48 #x89 #xe7                     ; mov rdi,rsp
     #x48 #xbe)                         ; mov rsi,CONTROL+8
   (nelisp-module--word-bytes (+ control 8))
   '(#x48 #x8b #x36 #x48 #xb8)          ; mov rsi,[rsi]; mov rax,ENTRY
   (nelisp-module--word-bytes entry)
   '(#xff #xd0 #x48 #xb9)               ; call rax; mov rcx,CONTROL
   (nelisp-module--word-bytes control)
   '(#x48 #x09 #x01                     ; or [rcx],rax
     #x48 #x8b #x44 #x24 #x40           ; mov rax,[rsp+64]
     #x48 #x8b #x54 #x24 #x48           ; mov rdx,[rsp+72]
     #xf3 #x0f #x7e #x44 #x24 #x50      ; movq xmm0,[rsp+80]
     #x48 #x83 #xc4 #x68                ; add rsp,104
     #x41 #x5f #x41 #x5e #x41 #x5d #x41 #x5c #x5b #x5d #xc3))) ; pop..; ret

(defconst nelisp-module--thunk-code
  '(#x53 #x48 #x89 #xfb                 ; push rbx; mov rbx,rdi
    #x48 #x8b #x7b #x08                 ; mov rdi,[rbx+8]
    #x48 #x8b #x73 #x10                 ; mov rsi,[rbx+16]
    #x48 #x8b #x53 #x18                 ; mov rdx,[rbx+24]
    #x48 #x8b #x4b #x20                 ; mov rcx,[rbx+32]
    #xff #x13                           ; call [rbx]
    #x48 #x89 #x43 #x28                 ; mov [rbx+40],rax
    #x31 #xc0 #x5b #xc3)                ; xor eax,eax; pop rbx; ret
  "Code that calls a C function through a six-word record.
`ptr-call' takes and returns fixnums; here all 64 bits survive.")

(defun nelisp-module--make-stubs ()
  "Write the machine code and return the value for `nelisp-module--state'."
  (require 'nelisp-native-load)
  (let* ((page (nelisp-module--map 8192 3))
         (control (+ page 4096))
         (thunk (+ page 256))
         (to-bits (+ page 336))
         (to-float (+ page 304))
         (check (+ page 320))
         (first (+ page 512))
         (count (length nelisp-module--entries))
         (entry (nelisp-native-load--symbol-addr "nelisp_module_callback_entry")))
    (if (nelisp-module--windows-p)
        (nelisp-module--write-bytes
         page
         (nelisp-module-w32--page
          entry control count
          (seq-position nelisp-module--entries '(nelisp-module--extract-time . 0))
          #'nelisp-module--word-bytes))
    (nelisp-module--write-bytes
     page (apply #'unibyte-string
                 (nelisp-module--common-code entry control)))
    (nelisp-module--write-bytes thunk (apply #'unibyte-string nelisp-module--thunk-code))
    ;; mov rax,CONTROL+64; movq [rax],xmm0; ret and movq xmm0,[rdi]; ret.
    ;; `ptr-call-typed' passes integers as fixnums, too short for a double.
    (nelisp-module--write-bytes
     to-bits (apply #'unibyte-string
                    (append '(#x48 #xb8) (nelisp-module--word-bytes (+ control 64))
                            '(#x66 #x0f #xd6 #x00 #xc3))))
    (nelisp-module--write-bytes to-float (unibyte-string #xf3 #x0f #x7e #x07 #xc3))
    ;; mov rax,[rdi+8]; mov eax,[rax+8]; ret: `non_local_exit_check'.
    (nelisp-module--write-bytes check (unibyte-string #x48 #x8b #x47 #x08 #x8b #x40 #x08 #xc3))
    (dotimes (i count)
      ;; mov eax,I; jmp PAGE.
      (let* ((stub (+ first (* i 16))) (distance (logand (- page (+ stub 10)) #xffffffff)))
        (nelisp-module--write-bytes
         stub (apply #'unibyte-string
                     (append (list #xb8 (logand i 255) (ash i -8) 0 0 #xe9)
                             (butlast (nelisp-module--word-bytes distance) 4)))))))
    (unless (if (nelisp-module--windows-p)
                (nelisp-module-w32--protect-code page 4096 (+ control 256))
              (= (syscall-direct 10 page 4096 5 0 0 0) 0))
      (signal 'module-load-failed (list "Cannot make the module stubs executable")))
    (vector (emacs-pid) thunk control to-bits to-float check first)))

(defun nelisp-module--state ()
  "Return the addresses of the stubs, making them once per process."
  (if (and nelisp-module--state (eq (aref nelisp-module--state 0) (emacs-pid)))
      nelisp-module--state
    ;; A saved image has the variables of another process, not its memory.
    (setq nelisp-module--blocks nil
          nelisp-module--state (nelisp-module--make-stubs))
    (nelisp-module--thread-switched)
    nelisp-module--state))

(defun nelisp-module--thread-switched ()
  "Make the calling thread the one that serves the calls of modules.
`make-thread's hand-over calls this when another thread goes on."
  (when (and nelisp-module--state (eq (aref nelisp-module--state 0) (emacs-pid)))
    (let ((control (aref nelisp-module--state 2)))
      (nelisp-module--write-word (+ control 8) (nelisp--native-env))
      (nelisp-module--write-word (+ control 16) (nelisp-module--thread-id)))))

(defalias 'nelisp-module--ptr-call (and (fboundp 'ptr-call) (symbol-function 'ptr-call))
  "`ptr-call', under a name that backtraces leave out.")

(defun nelisp-module--call (record function &rest arguments)
  "Call the C FUNCTION with up to four integer ARGUMENTS.
RECORD is the address of 48 bytes for the call.  Return the address of the
result, or signal if a callback could not even record its error."
  (let ((address record) (state nelisp-module--state))
    (nelisp-module--write-word address function)
    (dolist (argument arguments)
      (setq address (+ address 8))
      (nelisp-module--write-word address argument))
    (nelisp-module--ptr-call (aref state 1) record 0 0 0 0 0)
    (unless (eq (ptr-read-u32 (aref state 2) 0) 0)
      (ptr-write-u64 (aref state 2) 0 0)
      (nelisp-module--memory-full))
    (+ record 40)))

(defun nelisp-module--float-bits (float)
  "Store FLOAT's representation at the control page and return its address."
  (ptr-call-typed (aref nelisp-module--state 3) 1 float 0 0 0 0 0)
  (+ (aref nelisp-module--state 2) 64))

;;;; Environments

;; An environment is a vector: serial number, address of its block, pending
;; exit (0, 1 signal, 2 throw), its symbol and data, values, their number.

(defun nelisp-module--make-env ()
  "Return a new live environment."
  (let* ((state (nelisp-module--state))
         (block (or (pop nelisp-module--blocks)
                    (let ((page (nelisp-module--map 16384 3)))
                      (dotimes (i 15)
                        (push (+ page (* nelisp-module--block-size (- 15 i)))
                              nelisp-module--blocks))
                      page)))
         (serial (1+ nelisp-module--serial)))
    (when (>= serial #x4000000) (setq serial 1))
    (while (gethash serial nelisp-module--envs) (setq serial (1+ serial)))
    (setq nelisp-module--serial serial)
    (when (eq (ptr-read-u32 block 0) 0)
      (ptr-write-u64 block 0 nelisp-module--env-size)
      (ptr-write-u64 block 8 (+ block 384))
      (let ((i 0) (first (aref state 6)))
        (while (< i 38)
          (ptr-write-u64 block (+ 16 (* 8 i)) (+ first (* 16 i)))
          (setq i (1+ i))))
      (unless nelisp-module--assertions
        (ptr-write-u64 block 32 (aref state 5))))
    (ptr-write-u64 block 384 serial)
    (ptr-write-u64 block 392 0)
    (let ((env (vector serial block 0 nil nil (make-vector 16 nil) 0)))
      (puthash serial env nelisp-module--envs)
      (puthash block env nelisp-module--envs)
      env)))

(defun nelisp-module--free-env (env)
  "End the lifetime of ENV and of its values."
  (remhash (aref env 0) nelisp-module--envs)
  (remhash (aref env 1) nelisp-module--envs)
  (aset env 5 nil)
  ;; With assertions every environment has an address of its own.
  (unless nelisp-module--assertions
    (push (aref env 1) nelisp-module--blocks)))

(defun nelisp-module--env-count ()
  (/ (hash-table-count nelisp-module--envs) 2))

(defun nelisp-module--set-exit (env kind symbol data)
  "Make the non-local exit KIND with SYMBOL and DATA pending in ENV."
  (when (eq (aref env 2) 0)
    (aset env 2 kind)
    (aset env 3 symbol)
    (aset env 4 data)
    (ptr-write-u64 (aref env 1) 392 kind)))

(defun nelisp-module--allocate (env object)
  "Return a new `emacs_value' of ENV for OBJECT."
  (let ((values (aref env 5)) (n (aref env 6)))
    (when (eq n (length values))
      (setq values (vconcat values (make-vector n nil)))
      (aset env 5 values))
    (aset values n object)
    (aset env 6 (1+ n))
    (+ (ash (aref env 0) 35) (ash (1+ n) 3))))

(defun nelisp-module--value (env object)
  "Return an `emacs_value' for OBJECT, or 0 if ENV has a pending exit."
  (if (eq (aref env 2) 0) (nelisp-module--allocate env object) 0))

(defun nelisp-module--abort (format &rest arguments)
  "Print a failed module assertion and abort."
  (let ((message (concat "Emacs module assertion: "
                         (apply #'format format arguments) "\n")))
    (princ message #'external-debugging-output)
    (syscall-direct 62 (emacs-pid) 6 0 0 0 0)
    (kill-emacs 134)))

(defun nelisp-module--value-count ()
  "Return the number of live local and global values."
  (let ((count (hash-table-count nelisp-module--globals)))
    (maphash (lambda (key env)
               (when (eq key (aref env 0)) (setq count (+ count (aref env 6)))))
             nelisp-module--envs)
    count))

(defun nelisp-module--object (word)
  "Return the object that the `emacs_value' WORD stands for."
  (let* ((serial (ash word -35)) (index (1- (ash (logand word #x7ffffffff) -3))))
    (or
     (if (eq serial 0)
         (let ((cell (gethash index nelisp-module--globals)))
           (and cell (or (aref cell 0) (setq serial nil))))
       (let ((env (gethash serial nelisp-module--envs)))
         (and env (>= index 0) (< index (aref env 6)) (eq (logand word 7) 0)
              (or (aref (aref env 5) index) (setq serial nil)))))
     ;; SERIAL is nil if the value exists and is nil.
     (and serial
          (if nelisp-module--assertions
              (nelisp-module--abort
               "Emacs value not found in %d values of %d environments"
               (nelisp-module--value-count) (nelisp-module--env-count))
            ;; GNU reads through the stale pointer here.
            (error "Invalid emacs_value"))))))

;;;; Objects

;; Module function: type, mark, id, documentation, interactive form, command
;; modes, minimum and maximum arity, C function, data, finalizer cell.
;; User pointer: type, mark, id, pointer, finalizer cell.
;;
;; A finalizer cell is a vector [POINTER FINALIZER] shared with
;; `nelisp-module--finalizers', which does not refer to the object itself.

(defvar nelisp-module--finalizers nil
  "List of (ID . CELL) of the objects that have a finalizer.")
(defvar nelisp-module--finalizable (make-hash-table :test 'eql :weakness 'value)
  "Map the ID of an object with a finalizer to the object, weakly.
The collector drops the entry with the object.")

(defun nelisp-module--set-finalizer (object cell finalizer)
  "Set OBJECT's FINALIZER, a C function or 0, in its CELL."
  (let ((id (aref object 2)))
    (aset cell 1 finalizer)
    (unless (or (eq finalizer 0) (gethash id nelisp-module--finalizable))
      (puthash id object nelisp-module--finalizable)
      (push (cons id cell) nelisp-module--finalizers))))

(defvar nelisp-module--collections 0
  "Value of `gcs-done' when finalizers ran last.")

(defun nelisp-module--run-finalizers ()
  "Call the finalizers of the objects that the collector has freed.
`garbage-collect' calls this.  After an automatic collection, the next
call of a module function does."
  (setq nelisp-module--collections gcs-done)
  (let ((rest nelisp-module--finalizers) (kept nil) (dead nil))
    (while rest
      (if (gethash (car (car rest)) nelisp-module--finalizable)
          (push (car rest) kept)
        (push (cdr (car rest)) dead))
      (setq rest (cdr rest)))
    (when dead
      (setq nelisp-module--finalizers (nreverse kept))
      (let ((nelisp-module--in-gc t)
            (record (car nelisp-module--blocks)))
        (if record
            (setq nelisp-module--blocks (cdr nelisp-module--blocks))
          (setq record (nelisp-module--map 4096 3)))
        (dolist (cell dead)
          (unless (eq (aref cell 1) 0)
            (nelisp-module--call (+ record 400) (aref cell 1) (aref cell 0))))
        (unless nelisp-module--assertions (push record nelisp-module--blocks))))))

(defun nelisp-module--check (object type predicate)
  (unless (nelisp-module--object-p object type)
    (signal 'wrong-type-argument (list predicate object))))

(defun nelisp-module--hex (word)
  "Return the C pointer WORD as printf's %p prints it."
  (if (eq word 0) "(nil)" (format "%#x" word)))

(defun nelisp-module--dladdr (address)
  "Return (SYMBOL . FILE) of the C function at ADDRESS, or nil."
  (when (and (not (nelisp-module--windows-p)) (nelisp-module--state))
    (let* ((info (+ (aref nelisp-module--state 2) 128))
           (function (nelisp-module--dlsym 0 "dladdr")))
      (unless (eq function 0)
        (nelisp-module--call (+ info 64) function address info)
        (unless (eq (ptr-read-u32 info 104) 0)
          (let ((file (nelisp-module--read-word info))
                (symbol (nelisp-module--read-word (+ info 16)))
                (base (nelisp-module--read-word (+ info 24))))
            (cons (and (/= symbol 0) (= base address)
                       (nelisp-module--read-cstring symbol))
                  (and (/= file 0) (nelisp-module--read-cstring file)))))))))

(defun nelisp-module--interactive-form (function)
  "Return the interactive form of the module FUNCTION."
  (aref function 4))

(defun nelisp-module--arity (function)
  "Return the arity of the module FUNCTION, as `func-arity'."
  (let ((max (aref function 7)))
    (cons (aref function 6) (if (< max 0) 'many max))))

(defun nelisp-module--print (object)
  "Return the printed representation of a module function or user pointer."
  (if (eq (type-of object) 'user-ptr)
      (format "#<user-ptr ptr=%s finalizer=%s>"
              (nelisp-module--hex (aref (aref object 3) 0))
              (nelisp-module--hex (aref (aref object 3) 1)))
    (let* ((cell (aref object 9)) (info (nelisp-module--dladdr (aref object 8))))
      (concat "#<module function "
              (or (car info) (concat "at " (nelisp-module--hex (aref object 8))))
              (and (/= (aref cell 0) 0)
                   (concat " with data " (nelisp-module--hex (aref cell 0))))
              (and (cdr info) (concat " from " (cdr info)))
              ">"))))

;;;; Strings, numbers and time

(defun nelisp-module--decode (bytes)
  "Return the multibyte string that the UTF-8 BYTES encode, or signal."
  (let ((string (string-to-multibyte (decode-coding-string bytes 'utf-8-unix))))
    (unless (nelisp-module--unicode-p string)
      (signal 'wrong-type-argument (list 'utf-8-string-p string)))
    string))

(defun nelisp-module--unicode-p (string)
  "Return non-nil if the multibyte STRING has only Unicode characters."
  (not (string-match-p "[^\0-\x10ffff]" string)))

(defun nelisp-module--encode (string)
  "Return the bytes that `copy_string_contents' copies for STRING."
  (cond ((not (multibyte-string-p string)) string)
        ((nelisp-module--unicode-p string)
         (encode-coding-string string 'utf-8-unix))
        (t (signal 'wrong-type-argument (list 'unicode-string-p string)))))

(defun nelisp-module--check-length (length)
  (unless (<= 0 length most-positive-fixnum) (signal 'overflow-error nil)))

(defun nelisp-module--timespec (time)
  "Return the Lisp TIME as (SECONDS . NANOSECONDS), rounded down."
  (let* ((ticks (car (time-convert time 1000000000)))
         (seconds (floor ticks 1000000000)))
    (unless (<= (- (ash 1 63)) seconds (1- (ash 1 63)))
      (error "Specified time is not representable"))
    (cons seconds (- ticks (* seconds 1000000000)))))

(defun nelisp-module--quit-p ()
  (and quit-flag (not inhibit-quit)))

(defun nelisp-module--maybe-quit ()
  "Quit if the user asked for it, as maybe_quit does."
  (when (nelisp-module--quit-p)
    (let ((flag quit-flag))
      (setq quit-flag nil)
      (cond ((eq flag 'kill-emacs) (kill-emacs))
            ((and throw-on-input (eq flag throw-on-input)) (throw throw-on-input t))
            (t (signal 'quit nil))))))

;;;; The functions of the environment

;; Each takes the environment and the address of the frame.  An integer
;; result is returned to the module.

(defsubst nelisp-module--arg (frame n)
  "Return argument register N of FRAME, unsigned."
  (nelisp-module--read-word (+ frame (* n 8))))

(defsubst nelisp-module--lisp-arg (frame n)
  "Return the object of the `emacs_value' in argument register N of FRAME."
  (nelisp-module--object (nelisp-module--read-word (+ frame (* n 8)))))

(defun nelisp-module--make-global-ref (_env frame)
  (let* ((object (nelisp-module--lisp-arg frame 1))
         (index (gethash object nelisp-module--global-keys)))
    (if index
        (let ((cell (gethash index nelisp-module--globals)))
          (aset cell 1 (1+ (aref cell 1))))
      (setq index nelisp-module--global-index
            nelisp-module--global-index (1+ index))
      (puthash object index nelisp-module--global-keys)
      (puthash index (vector object 1) nelisp-module--globals))
    (ash (1+ index) 3)))

(defun nelisp-module--free-global-ref (_env frame)
  (let* ((word (nelisp-module--arg frame 1))
         (object (nelisp-module--object word))
         (index (gethash object nelisp-module--global-keys)))
    (when (and nelisp-module--assertions (/= (ash word -35) 0))
      (nelisp-module--abort "Global value was not found in list of %d globals"
                            (hash-table-count nelisp-module--globals)))
    (when index
      (let ((cell (gethash index nelisp-module--globals)))
        (aset cell 1 (1- (aref cell 1)))
        (when (eq (aref cell 1) 0)
          (remhash index nelisp-module--globals)
          (remhash object nelisp-module--global-keys))))
    0))

(defun nelisp-module--exit-check (env _frame) (aref env 2))

(defun nelisp-module--exit-clear (env _frame)
  (aset env 2 0)
  (aset env 3 nil)
  (aset env 4 nil)
  (ptr-write-u64 (aref env 1) 392 0)
  0)

(defun nelisp-module--exit-get (env frame)
  (let ((kind (aref env 2)))
    (unless (eq kind 0)
      (nelisp-module--write-word (nelisp-module--arg frame 1)
                                 (nelisp-module--allocate env (aref env 3)))
      (nelisp-module--write-word (nelisp-module--arg frame 2)
                                 (nelisp-module--allocate env (aref env 4))))
    kind))

(defun nelisp-module--exit-signal (env frame)
  (when (eq (aref env 2) 0)
    (nelisp-module--set-exit env 1 (nelisp-module--lisp-arg frame 1)
                             (nelisp-module--lisp-arg frame 2)))
  0)

(defun nelisp-module--exit-throw (env frame)
  (when (eq (aref env 2) 0)
    (nelisp-module--set-exit env 2 (nelisp-module--lisp-arg frame 1)
                             (nelisp-module--lisp-arg frame 2)))
  0)

(defun nelisp-module--make-function (env frame)
  (let ((min (nelisp-module--read-signed (+ frame 8)))
        (max (nelisp-module--read-signed (+ frame 16)))
        (docstring (nelisp-module--arg frame 4)))
    (unless (and (<= 0 min)
                 (if (< max 0)
                     (and (<= min most-positive-fixnum) (= max -2))
                   (<= min max most-positive-fixnum)))
      (signal 'invalid-arity (list min max)))
    (nelisp-module--value
     env
     (record 'module-function nelisp-module--mark
             (setq nelisp-module--id (1+ nelisp-module--id))
             (unless (eq docstring 0)
               (nelisp-module--decode (nelisp-module--read-cstring docstring)))
             nil nil min max (nelisp-module--arg frame 3)
             (vector (nelisp-module--arg frame 5) 0)))))

(defun nelisp-module--funcall-1 (env frame)
  (let* ((function (nelisp-module--lisp-arg frame 1))
         (count (nelisp-module--read-signed (+ frame 16)))
         (address (+ (nelisp-module--arg frame 3) (* 8 count)))
         (arguments nil))
    (while (> count 0)
      (setq address (- address 8) count (1- count))
      (push (nelisp-module--object (nelisp-module--read-word address)) arguments))
    (nelisp-module--value env (nelisp-backtrace--apply function arguments))))

(defun nelisp-module--intern (env frame)
  ;; GNU interns the bytes as a unibyte name; the manual allows only ASCII.
  (nelisp-module--value
   env (intern (nelisp-module--read-cstring (nelisp-module--arg frame 1)))))

(defun nelisp-module--type-of (env frame)
  (nelisp-module--value env (type-of (nelisp-module--lisp-arg frame 1))))

(defun nelisp-module--is-not-nil (_env frame)
  (if (nelisp-module--lisp-arg frame 1) 1 0))

(defun nelisp-module--eq (_env frame)
  (if (eq (nelisp-module--lisp-arg frame 1) (nelisp-module--lisp-arg frame 2)) 1 0))

(defun nelisp-module--extract-integer (_env frame)
  (let ((n (nelisp-module--lisp-arg frame 1)))
    (unless (integerp n) (signal 'wrong-type-argument (list 'integerp n)))
    (unless (or (fixnump n) (<= (- (ash 1 63)) n (1- (ash 1 63))))
      (signal 'overflow-error (list n)))
    n))

(defun nelisp-module--make-integer (env frame)
  (nelisp-module--value env (nelisp-module--read-signed (+ frame 8))))

(defun nelisp-module--extract-float (_env frame)
  (let ((x (nelisp-module--lisp-arg frame 1)))
    (unless (floatp x) (signal 'wrong-type-argument (list 'floatp x)))
    (let ((bits (nelisp-module--float-bits x)))
      (ptr-write-u32 frame 80 (ptr-read-u32 bits 0))
      (ptr-write-u32 frame 84 (ptr-read-u32 bits 4))
      0)))

(defun nelisp-module--make-float (env frame)
  (nelisp-module--value
   env (ptr-call-typed (aref nelisp-module--state 4) 16 (+ frame 48) 0 0 0 0 0)))

(defun nelisp-module--too-small (address actual required)
  (nelisp-module--write-word address required)
  (signal 'memory-buffer-too-small (list actual required)))

(defun nelisp-module--copy-string-contents (_env frame)
  (let ((string (nelisp-module--lisp-arg frame 1))
        (buffer (nelisp-module--arg frame 2))
        (length (nelisp-module--arg frame 3)))
    (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
    (let* ((bytes (nelisp-module--encode string))
           (required (1+ (length bytes))))
      (if (eq buffer 0)
          (nelisp-module--write-word length required)
        (let ((actual (nelisp-module--read-signed length)))
          (when (< actual required)
            (nelisp-module--too-small length actual required)))
        (nelisp-module--write-word length required)
        (unless (eq required 1) (nelisp-module--write-bytes buffer bytes))
        (ptr-write-u8 buffer (1- required) 0))
      1)))

(defun nelisp-module--make-string (env frame)
  (let ((length (nelisp-module--read-signed (+ frame 16))))
    (nelisp-module--check-length length)
    (nelisp-module--value
     env (if (eq length 0) (string-to-multibyte "")
           (nelisp-module--decode
            (nelisp-module--read-bytes (nelisp-module--arg frame 1) length))))))

(defun nelisp-module--make-unibyte-string (env frame)
  (let ((length (nelisp-module--read-signed (+ frame 16))))
    (nelisp-module--check-length length)
    (nelisp-module--value
     env (if (eq length 0) ""
           (nelisp-module--read-bytes (nelisp-module--arg frame 1) length)))))

(defun nelisp-module--make-user-ptr (env frame)
  (let* ((cell (vector (nelisp-module--arg frame 2) 0))
         (object (record 'user-ptr nelisp-module--mark
                         (setq nelisp-module--id (1+ nelisp-module--id))
                         cell)))
    (nelisp-module--set-finalizer object cell (nelisp-module--arg frame 1))
    (nelisp-module--value env object)))

(defun nelisp-module--user-cell (frame)
  "Return the cell of the user pointer in argument 1 of FRAME."
  (let ((object (nelisp-module--lisp-arg frame 1)))
    (nelisp-module--check object 'user-ptr 'user-ptrp)
    (aref object 3)))

(defun nelisp-module--get-user-ptr (_env frame)
  (aref (nelisp-module--user-cell frame) 0))

(defun nelisp-module--set-user-ptr (_env frame)
  (aset (nelisp-module--user-cell frame) 0 (nelisp-module--arg frame 2))
  0)

(defun nelisp-module--get-user-finalizer (_env frame)
  (aref (nelisp-module--user-cell frame) 1))

(defun nelisp-module--set-user-finalizer (_env frame)
  (nelisp-module--set-finalizer (nelisp-module--lisp-arg frame 1)
                                (nelisp-module--user-cell frame)
                                (nelisp-module--arg frame 2))
  0)

(defun nelisp-module--vector-slot (frame)
  "Check the vector and index of FRAME and return the index."
  (let ((vector (nelisp-module--lisp-arg frame 1))
        (index (nelisp-module--read-signed (+ frame 16))))
    (unless (vectorp vector) (signal 'wrong-type-argument (list 'vectorp vector)))
    (unless (and (<= 0 index) (< index (length vector)))
      (signal 'args-out-of-range (list vector index)))
    index))

(defun nelisp-module--vec-get (env frame)
  (let ((index (nelisp-module--vector-slot frame)))
    (nelisp-module--value env (aref (nelisp-module--lisp-arg frame 1) index))))

(defun nelisp-module--vec-set (_env frame)
  (let ((index (nelisp-module--vector-slot frame)))
    (aset (nelisp-module--lisp-arg frame 1) index (nelisp-module--lisp-arg frame 3))
    0))

(defun nelisp-module--vec-size (_env frame)
  (let ((vector (nelisp-module--lisp-arg frame 1)))
    (unless (vectorp vector) (signal 'wrong-type-argument (list 'vectorp vector)))
    (length vector)))

(defun nelisp-module--should-quit (_env _frame)
  (if (nelisp-module--quit-p) 1 0))

(defun nelisp-module--process-input (_env _frame)
  (nelisp-module--maybe-quit)
  0)

(defun nelisp-module--extract-time (_env frame)
  (let ((time (nelisp-module--timespec (nelisp-module--lisp-arg frame 1))))
    (if (nelisp-module--windows-p)
        ;; The third slot is the result's address, which is also returned.
        (let ((result (nelisp-module--arg frame 2)))
          (nelisp-module--write-word result (car time))
          (nelisp-module--write-word (+ result 8) (cdr time))
          result)
      (ptr-write-u64 frame 72 (cdr time))
      (car time))))

(defun nelisp-module--make-time (env frame)
  (let* ((windows (nelisp-module--windows-p))
         ;; Win64 passes the address of the struct; tv_nsec is a `long'.
         (struct (if windows (nelisp-module--arg frame 1) (+ frame 8))))
    (nelisp-module--value
     env (cons (+ (* (nelisp-module--read-signed struct) 1000000000)
                  (if windows
                      (nelisp-module--read-int (+ struct 8))
                    (nelisp-module--read-signed (+ struct 8))))
               1000000000))))

(defun nelisp-module--extract-big-integer (_env frame)
  (let ((n (nelisp-module--lisp-arg frame 1))
        (sign (nelisp-module--arg frame 2))
        (count (nelisp-module--arg frame 3))
        (magnitude (nelisp-module--arg frame 4)))
    (unless (integerp n) (signal 'wrong-type-argument (list 'integerp n)))
    (unless (eq sign 0)
      (ptr-write-u32 sign 0 (cond ((> n 0) 1) ((< n 0) #xffffffff) (t 0))))
    (unless (or (eq count 0) (eq n 0))
      (let ((required 0) (rest (abs n)))
        (while (/= rest 0) (setq rest (ash rest -64) required (1+ required)))
        (if (eq magnitude 0)
            (nelisp-module--write-word count required)
          (let ((actual (nelisp-module--read-signed count)))
            (when (< actual required)
              (nelisp-module--too-small count actual required)))
          (setq rest (abs n))
          (while (/= rest 0)
            (nelisp-module--write-word magnitude rest)
            (setq rest (ash rest -64) magnitude (+ magnitude 8))))))
    1))

(defun nelisp-module--make-big-integer (env frame)
  (let ((sign (nelisp-module--read-int (+ frame 8)))
        (count (nelisp-module--read-signed (+ frame 16)))
        (magnitude (nelisp-module--arg frame 3))
        (n 0))
    (unless (eq sign 0)
      (while (> count 0)
        (setq count (1- count)
              n (logior (ash n 64)
                        (nelisp-module--read-word (+ magnitude (* 8 count)))))))
    (nelisp-module--value env (if (< sign 0) (- n) n))))

(defun nelisp-module--function-arg (frame)
  "Return the module function in argument 1 of FRAME."
  (let ((function (nelisp-module--lisp-arg frame 1)))
    (nelisp-module--check function 'module-function 'module-function-p)
    function))

(defun nelisp-module--get-function-finalizer (_env frame)
  (aref (aref (nelisp-module--function-arg frame) 9) 1))

(defun nelisp-module--set-function-finalizer (_env frame)
  (let ((function (nelisp-module--function-arg frame)))
    (nelisp-module--set-finalizer function (aref function 9)
                                  (nelisp-module--arg frame 2))
    0))

(defun nelisp-module--open-channel (_env frame)
  (when (nelisp-module--windows-p)
    ;; GNU returns a C runtime file descriptor (_open_osfhandle).
    (error "Module channels are not supported on Windows"))
  (emacs-cc-pipe-process-1--open-channel (nelisp-module--lisp-arg frame 1)))

(defun nelisp-module--make-interactive (_env frame)
  (let ((function (nelisp-module--function-arg frame))
        (spec (nelisp-module--lisp-arg frame 2)))
    (aset function 4 (if spec (list 'interactive spec) '(interactive)))
    0))

(defconst nelisp-module--entries
  ;; The order of the pointers in `struct emacs_env_31'.  The number is the
  ;; result when an exit is pending or happens; nil marks the functions
  ;; that also run with a pending exit.
  [(nelisp-module--make-global-ref . 0) (nelisp-module--free-global-ref . 0)
   (nelisp-module--exit-check) (nelisp-module--exit-clear)
   (nelisp-module--exit-get) (nelisp-module--exit-signal)
   (nelisp-module--exit-throw)
   (nelisp-module--make-function . 0) (nelisp-module--funcall-1 . 0)
   (nelisp-module--intern . 0) (nelisp-module--type-of . 0)
   (nelisp-module--is-not-nil . 0) (nelisp-module--eq . 0)
   (nelisp-module--extract-integer . 0) (nelisp-module--make-integer . 0)
   (nelisp-module--extract-float . 0) (nelisp-module--make-float . 0)
   (nelisp-module--copy-string-contents . 0) (nelisp-module--make-string . 0)
   (nelisp-module--make-user-ptr . 0) (nelisp-module--get-user-ptr . 0)
   (nelisp-module--set-user-ptr . 0) (nelisp-module--get-user-finalizer . 0)
   (nelisp-module--set-user-finalizer . 0) (nelisp-module--vec-get . 0)
   (nelisp-module--vec-set . 0) (nelisp-module--vec-size . 0)
   (nelisp-module--should-quit . 0) (nelisp-module--process-input . 1)
   (nelisp-module--extract-time . 0) (nelisp-module--make-time . 0)
   (nelisp-module--extract-big-integer . 0) (nelisp-module--make-big-integer . 0)
   (nelisp-module--get-function-finalizer . 0)
   (nelisp-module--set-function-finalizer . 0) (nelisp-module--open-channel . -1)
   (nelisp-module--make-interactive . 0) (nelisp-module--make-unibyte-string . 0)
   ;; Not in the table: `get_environment' of `struct emacs_runtime'.
   (nelisp-module--get-environment)]
  "The functions behind the stubs.")

(defun nelisp-module--get-environment (runtime)
  "Return the address of the environment of the live RUNTIME."
  (let ((entry (assq runtime nelisp-module--runtimes)))
    (cond (entry (aref (cdr entry) 1))
          (nelisp-module--assertions
           (nelisp-module--abort "Runtime pointer not found in list of %d runtimes"
                                 (length nelisp-module--runtimes)))
          (t 0))))

(defun nelisp-module--maybe-debug (err)
  "Enter the debugger for ERR if the user wants that.
This is GNU's maybe_call_debugger (eval.c): the handler around every
environment function has the condition `debug'."
  (let ((conditions (get (car err) 'error-conditions)))
    (when (and (not inhibit-debugger)
               (if (memq 'quit conditions) debug-on-quit
                 (if (consp debug-on-error)
                     (let (found)
                       (dolist (condition conditions found)
                         (when (memq condition debug-on-error) (setq found t))))
                   debug-on-error))
               (< internal-when-entered-debugger num-nonmacro-input-events)
               (let ((ignored debug-ignored-errors) (skip nil))
                 (while (and (consp ignored) (not skip))
                   (setq skip (if (stringp (car ignored))
                                  (string-match-p (car ignored) (error-message-string err))
                                (memq (car ignored) conditions))
                         ignored (cdr ignored)))
                 (not skip)))
      (setq internal-when-entered-debugger num-nonmacro-input-events)
      (let ((debugger-may-continue t) (inhibit-redisplay nil) (inhibit-debugger t)
            (inhibit-changing-match-data nil))
        (funcall debugger 'error err)))))

(defun nelisp-module--callback (frame)
  "Serve the call of an environment function whose registers are at FRAME."
  (let* ((index (ptr-read-u32 frame 56))
         (entry (aref nelisp-module--entries index))
         (address (nelisp-module--read-word frame)))
    (when nelisp-module--assertions
      (cond ((/= (nelisp-module--thread-id)
                 (nelisp-module--read-word (+ (aref nelisp-module--state 2) 16)))
             (nelisp-module--abort
              "Module function called from outside the current Lisp thread"))
            (nelisp-module--in-gc
             (nelisp-module--abort "Module function called during garbage collection"))))
    (if (eq index 38)
        (nelisp-module--write-word (+ frame 64) (nelisp-module--get-environment address))
      (let ((env (gethash address nelisp-module--envs)))
        (cond
         ((null env)
          (when nelisp-module--assertions
            (nelisp-module--abort
             "Environment pointer not found in list of %d environments"
             (nelisp-module--env-count)))
          (nelisp-module--write-word (+ frame 64) (or (cdr entry) 0)))
         ((and (cdr entry) (not (eq (aref env 2) 0)))
          (nelisp-module--write-word (+ frame 64) (cdr entry)))
         (t
          (nelisp-module--write-word
           (+ frame 64)
           (condition-case err
               (funcall (car entry) env frame)
             ;; Like GNU's CATCHER_ALL_DEBUGGABLE.
             ((debug t)
              (nelisp-module--maybe-debug err)
              (nelisp-module--set-exit env 1 (car err) (cdr err))
              (or (cdr entry) 0))))))))))

(defun nelisp-module--note-exit (frame kind symbol data)
  "Record the exit KIND that left `nelisp-module--callback' for FRAME.
The native entry calls this for a throw, and for a signal outside of the
handler above."
  (let ((env (gethash (nelisp-module--read-word frame) nelisp-module--envs)))
    (when env (nelisp-module--set-exit env kind symbol data))
    (nelisp-module--write-word
     (+ frame 64) (or (cdr (aref nelisp-module--entries (ptr-read-u32 frame 56))) 0))))

;;;; Calling a module

(defun nelisp-module--leave (env)
  "Do the non-local exit that is pending in ENV, if any."
  (nelisp-module--maybe-quit)
  (let ((kind (aref env 2)))
    (cond ((eq kind 1)
           (nelisp-backtrace--note-signal (aref env 3) (aref env 4))
           (signal (aref env 3) (aref env 4)))
          ((eq kind 2) (throw (aref env 3) (aref env 4))))))

(defun nelisp-module--funcall (function &rest arguments)
  "Call the module FUNCTION with ARGUMENTS.
The evaluator calls this for a record of type `module-function'."
  (unless (module-function-p function)
    (signal 'invalid-function (list function)))
  (when (and nelisp-module--finalizers
             (not (eq nelisp-module--collections gcs-done)))
    (nelisp-module--run-finalizers))
  (let ((count (length arguments)) (max (aref function 7)))
    (unless (and (<= (aref function 6) count) (or (< max 0) (<= count max)))
      (signal 'wrong-number-of-arguments (list function count)))
    (let* ((env (nelisp-module--make-env))
           (block (aref env 1))
           (large (and (> count nelisp-module--block-args)
                       (logand (+ (* 8 count) 4095) -4096)))
           (vector (cond ((eq count 0) 0)
                         (large (nelisp-module--map large 3))
                         (t (+ block 448))))
           (address vector))
      (unwind-protect
          (progn
            (while arguments
              (nelisp-module--write-word
               address (nelisp-module--allocate env (car arguments)))
              (setq address (+ address 8) arguments (cdr arguments)))
            (let ((result (nelisp-module--read-word
                           (nelisp-module--call (+ block 400) (aref function 8)
                                                block count vector
                                                (aref (aref function 9) 0)))))
              (nelisp-module--leave env)
              (nelisp-module--object result)))
        (when large (nelisp-module--unmap vector large))
        (nelisp-module--free-env env)))))

(defun nelisp-module--dl (name &rest arguments)
  "Call the dynamic loader function NAME."
  (apply #'nl-ffi-call name arguments))

(defun nelisp-module--with-cstring (string function)
  "Call FUNCTION with the address of the bytes of STRING, NUL-terminated."
  (let* ((bytes (if (multibyte-string-p string)
                    (encode-coding-string string 'utf-8-unix) string))
         (size (logand (+ (length bytes) 4096) -4096))
         (address (nelisp-module--map size 3)))
    (unwind-protect
        (progn (unless (equal bytes "") (nelisp-module--write-bytes address bytes))
               (funcall function address))
      (nelisp-module--unmap address size))))

(defun nelisp-module--dlsym (handle name)
  "Return the address of NAME in HANDLE, or 0."
  (if (nelisp-module--windows-p)
      (nelisp-module-w32--export handle name #'nelisp-module--with-cstring)
    (nelisp-module--with-cstring
     name (lambda (address) (nelisp-module--dl "dlsym" handle address)))))

(defun nelisp-module--dlopen (file)
  "Open the shared object FILE and return its handle, or signal."
  (if (nelisp-module--windows-p)
      (let ((result (nelisp-module-w32--load-library
                     file #'nelisp-module--with-cstring)))
        (when (eq (car result) 0)
          (signal 'module-open-failed
                  (list file (format "LoadLibrary error %d" (cdr result)))))
        (car result))
  (nelisp-module--with-cstring
   file
   (lambda (address)
     ;; RTLD_LAZY | RTLD_GLOBAL, as dynlib_open.
     (let ((handle (nelisp-module--dl "dlopen" address #x101)))
       (when (eq handle 0)
         (signal 'module-open-failed
                 (list file (nelisp-module--read-cstring
                             (nelisp-module--dl "dlerror")))))
       handle)))))

(defun nelisp-module--init (file)
  "Load the module FILE."
  (let ((handle (nelisp-module--dlopen file)) init)
    (when (eq (nelisp-module--dlsym handle "plugin_is_GPL_compatible") 0)
      (signal 'module-not-gpl-compatible (list file)))
    (setq init (nelisp-module--dlsym handle "emacs_module_init"))
    (when (eq init 0) (signal 'missing-module-init-function (list file)))
    ;; The runtime structure is in the argument area of a second block that
    ;; has an address of its own: size, private part, `get_environment'.
    (let* ((env (nelisp-module--make-env))
           (runtime (+ (aref env 1) 448))
           (state nelisp-module--state))
      (ptr-write-u64 runtime 0 24)
      (ptr-write-u64 runtime 8 (aref env 1))
      (ptr-write-u64 runtime 16 (+ (aref state 6) (* 16 38)))
      (unwind-protect
          (let ((result
                 (let ((nelisp-module--runtimes
                        (cons (cons runtime env) nelisp-module--runtimes)))
                   (nelisp-module--read-int
                    (nelisp-module--call (+ (aref env 1) 400) init runtime)))))
            (nelisp-module--maybe-quit)
            (unless (eq result 0) (signal 'module-init-failed (list file result)))
            (nelisp-module--leave env)
            t)
        (nelisp-module--free-env env)))))

(defun nelisp-module--open-error (file)
  "Signal GNU's error for the module FILE in a runtime without `dlopen'."
  (let* ((path (if (string-match "\0" file) (substring file 0 (match-beginning 0)) file))
         (reason
          (cond
           ((string-empty-p path) nil)
           ((file-directory-p path) "cannot read file data: Is a directory")
           ((not (file-exists-p path))
            "cannot open shared object file: No such file or directory")
           (t "invalid ELF header"))))
    (if (null reason)
        (signal 'module-not-gpl-compatible (list file))
      (signal 'module-open-failed (list file (concat path ": " reason))))))

(defun module-load (&rest arguments)
  "Load module FILE."
  (unless (= (length arguments) 1)
    (signal 'wrong-number-of-arguments
            (list 'module-load (length arguments))))
  (let ((file (car arguments)))
    (unless (stringp file)
      (signal 'wrong-type-argument (list 'stringp file)))
    (unless (nelisp-module--windows-p)
      (condition-case nil
          (nelisp-module--dl "dlerror")
        ;; The statically linked runtime.
        (nelisp-unsupported-primitive (nelisp-module--open-error file))))
    (nelisp-module--init file)))

;; GNU's backtraces show only the module function, not what serves it.
(dolist (function '(nelisp-module--funcall nelisp-module--call
                    nelisp-module--ptr-call nelisp-module--callback
                    nelisp-module--note-exit nelisp-module--leave
                    nelisp-module--funcall-1 nelisp-module--maybe-debug))
  (put function 'nelisp-backtrace--hidden t))

(provide 'emacs-cc-emacs-module-1)
;;; emacs-cc-emacs-module-1.el ends here
