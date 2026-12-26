;;; emacs-cc-emacs-module-w32.el --- dynamic modules on Windows -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; What emacs-cc-emacs-module-1.el needs from the system on x86-64 Windows:
;; the Win64 machine code between C and Lisp, pages from VirtualAlloc, and
;; LoadLibraryW with GetProcAddress (GNU src/dynlib.c, WINDOWSNT).
;;
;; The stubs give the Lisp side the same frame as on System V (six integer
;; arguments, then the float argument, the entry's number and the results),
;; so only the two entries that pass a `struct timespec' by value differ:
;; Win64 passes such a struct by address, and returns it through a hidden
;; first argument.  `nelisp-module-w32--page' is pure, so that
;; test/emacs-module-w32-stub-test.el can run its code on Linux.

;;; Code:

(eval-when-compile (require 'cl-lib))

(declare-function nelisp-native-windows-call "nelisp-native-windows")
(declare-function nelisp-native-windows-wide "nelisp-native-windows")
(declare-function nelisp-native-windows-free "nelisp-native-windows")
(declare-function ptr-call "ext:runtime")

(defconst nelisp-module-w32--thunk-code
  '(#x53 #x48 #x89 #xcb                 ; push rbx; mov rbx,rcx
    #x48 #x8b #x4b #x08                 ; mov rcx,[rbx+8]
    #x48 #x8b #x53 #x10                 ; mov rdx,[rbx+16]
    #x4c #x8b #x43 #x18                 ; mov r8,[rbx+24]
    #x4c #x8b #x4b #x20                 ; mov r9,[rbx+32]
    #x48 #x83 #xec #x20                 ; sub rsp,32
    #xff #x13                           ; call [rbx]
    #x48 #x83 #xc4 #x20                 ; add rsp,32
    #x48 #x89 #x43 #x28                 ; mov [rbx+40],rax
    #x31 #xc0 #x5b #xc3)                ; xor eax,eax; pop rbx; ret
  "Code that calls a Win64 C function through a six-word record.")

(defconst nelisp-module-w32--time-adapter
  '(#x49 #x89 #xc9                      ; mov r9,rcx   (hidden result)
    #x48 #x89 #xd1                      ; mov rcx,rdx  (env)
    #x4c #x89 #xc2                      ; mov rdx,r8   (value)
    #x4d #x89 #xc8)                     ; mov r8,r9
  "Argument shuffle of `extract_time', whose result is a hidden argument.")

(defun nelisp-module-w32--common-code (entry control word-bytes)
  "Return the shared body of the Win64 stubs as a list of bytes.
ENTRY, CONTROL and the frame are as in `nelisp-module--common-code';
WORD-BYTES turns an address into its eight bytes."
  (append
   '(#x55 #x48 #x89 #xe5                ; push rbp; mov rbp,rsp
     #x53 #x41 #x54 #x41 #x55 #x41 #x56 #x41 #x57 ; push rbx,r12-r15
     #x56 #x57                          ; push rsi; push rdi
     #x48 #x81 #xec #x88 #x00 #x00 #x00 ; sub rsp,136: shadow 32, frame 104
     #x48 #x89 #x4c #x24 #x20           ; mov [rsp+32],rcx
     #x48 #x89 #x54 #x24 #x28           ; mov [rsp+40],rdx
     #x4c #x89 #x44 #x24 #x30           ; mov [rsp+48],r8
     #x4c #x89 #x4c #x24 #x38           ; mov [rsp+56],r9
     #x48 #x89 #x44 #x24 #x58           ; mov [rsp+88],rax   (entry number)
     #x48 #x8b #x45 #x30                ; mov rax,[rbp+48]   (argument 5)
     #x48 #x89 #x44 #x24 #x40           ; mov [rsp+64],rax
     #x48 #x8b #x45 #x38                ; mov rax,[rbp+56]   (argument 6)
     #x48 #x89 #x44 #x24 #x48           ; mov [rsp+72],rax
     #x66 #x0f #xd6 #x4c #x24 #x50      ; movq [rsp+80],xmm1 (double argument 2)
     #x31 #xc0                          ; xor eax,eax
     #x48 #x89 #x44 #x24 #x60           ; mov [rsp+96],rax
     #x48 #x89 #x44 #x24 #x68           ; mov [rsp+104],rax
     #x48 #x89 #x44 #x24 #x70           ; mov [rsp+112],rax
     #x48 #x8d #x4c #x24 #x20           ; lea rcx,[rsp+32]
     #x48 #xba)                         ; mov rdx,CONTROL+8
   (funcall word-bytes (+ control 8))
   '(#x48 #x8b #x12 #x48 #xb8)          ; mov rdx,[rdx]; mov rax,ENTRY
   (funcall word-bytes entry)
   '(#xff #xd0 #x48 #xb9)               ; call rax; mov rcx,CONTROL
   (funcall word-bytes control)
   '(#x48 #x09 #x01                     ; or [rcx],rax
     #x48 #x8b #x44 #x24 #x60           ; mov rax,[rsp+96]
     #x48 #x8b #x54 #x24 #x68           ; mov rdx,[rsp+104]
     #xf3 #x0f #x7e #x44 #x24 #x70      ; movq xmm0,[rsp+112]
     #x48 #x81 #xc4 #x88 #x00 #x00 #x00 ; add rsp,136
     #x5f #x5e #x41 #x5f #x41 #x5e #x41 #x5d #x41 #x5c #x5b #x5d #xc3)))

(defun nelisp-module-w32--page (entry control count time-index word-bytes)
  "Return the 4096-byte code page as a unibyte string.
ENTRY and CONTROL are as for the stubs, COUNT is their number, TIME-INDEX
the number of `extract_time' and WORD-BYTES turns an address into bytes."
  ;; An ASCII fill makes the string unibyte.
  (let ((page (make-string 4096 0)))
    (cl-flet ((place (offset bytes)
                (dolist (byte bytes)
                  (aset page offset byte)
                  (setq offset (1+ offset))))
              (jump (from to)
                ;; The four bytes of a jmp rel32 that ends at FROM.
                (butlast (funcall word-bytes (logand (- to from) #xffffffff)) 4)))
      (place 0 (nelisp-module-w32--common-code entry control word-bytes))
      (place 256 nelisp-module-w32--thunk-code)
      (place 304 '(#xf3 #x0f #x7e #x01 #xc3))  ; movq xmm0,[rcx]; ret
      (place 320 '(#x48 #x8b #x41 #x08 #x8b #x40 #x08 #xc3)) ; non_local_exit_check
      (place 336 (append '(#x48 #xb8) (funcall word-bytes (+ control 64))
                         '(#x66 #x0f #xd6 #x00 #xc3))) ; movq [rax],xmm0; ret
      (dotimes (i count)
        (let ((stub (+ 512 (* i 16)))
              (number (list #xb8 (logand i 255) (ash i -8) 0 0 #xe9)))
          (if (eq i time-index)
              (let ((after (+ 384 (length nelisp-module-w32--time-adapter) 10)))
                (place 384 (append nelisp-module-w32--time-adapter number
                                   (jump after 0)))
                (place stub (cons #xe9 (jump (+ stub 5) 384))))
            (place stub (append number (jump (+ stub 10) 0)))))))
    page))

;;;; System

(defun nelisp-module-w32--map (size)
  "Return the address of SIZE fresh read-write bytes, or 0."
  (require 'nelisp-native-windows)
  ;; MEM_COMMIT | MEM_RESERVE, PAGE_READWRITE.
  (nelisp-native-windows-call "VirtualAlloc" 0 size #x3000 4))

(defun nelisp-module-w32--unmap (address)
  (nelisp-native-windows-call "VirtualFree" address 0 #x8000))

(defun nelisp-module-w32--protect-code (address size scratch)
  "Make SIZE bytes at ADDRESS executable; SCRATCH is four writable bytes.
Return non-nil on success."
  ;; PAGE_EXECUTE_READ.
  (= 1 (nelisp-native-windows-call "VirtualProtect" address size #x20 scratch)))

(defvar nelisp-module-w32--exports nil
  "Addresses of the kernel32 functions that have no fixed FFI entry.")

(defun nelisp-module-w32--export (module name map)
  "Return the address of NAME in MODULE, or 0.
MAP is a function of a string and a function, as
`nelisp-module--with-cstring'."
  (funcall map name (lambda (address)
                      (nelisp-native-windows-call "GetProcAddress" module address))))

(defun nelisp-module-w32--kernel (name map)
  "Call the kernel32 function NAME's address, cached per process."
  (require 'nelisp-native-windows)
  (let ((entry (assoc name nelisp-module-w32--exports)))
    (unless (and entry (eq (cadr entry) (emacs-pid)))
      (let* ((wide (nelisp-native-windows-wide "kernel32.dll"))
             (kernel (nelisp-native-windows-call "GetModuleHandleW" wide)))
        (nelisp-native-windows-free wide)
        (setq entry (list name (emacs-pid)
                          (nelisp-module-w32--export kernel name map)))
        (push entry nelisp-module-w32--exports)))
    (nth 2 entry)))

(defun nelisp-module-w32--thread-id (map)
  (ptr-call (nelisp-module-w32--kernel "GetCurrentThreadId" map) 0 0 0 0 0 0))

(defun nelisp-module-w32--load-library (file map)
  "Load the DLL FILE; return (HANDLE . ERROR-CODE)."
  (require 'nelisp-native-windows)
  (let* ((load (nelisp-module-w32--kernel "LoadLibraryW" map))
         (wide (nelisp-native-windows-wide
                (subst-char-in-string ?/ ?\\ (expand-file-name file))))
         (handle (unwind-protect (ptr-call load wide 0 0 0 0 0)
                   (nelisp-native-windows-free wide))))
    (cons handle
          (if (eq handle 0)
              (ptr-call (nelisp-module-w32--kernel "GetLastError" map) 0 0 0 0 0 0)
            0))))

(provide 'emacs-cc-emacs-module-w32)
;;; emacs-cc-emacs-module-w32.el ends here
