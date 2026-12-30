;;; nelisp-runtime-library-windows.el --- Win64 complete runtime DLL -*- lexical-binding: t; -*-

;;; Commentary:

;; The Windows product reuses the Linux private entry points (handles,
;; calls, errors) and replaces only what touches the operating system:
;;
;; - the public entries switch to a private stack (the host's stack is far
;;   smaller than the one the reader's frames assume);
;; - VirtualAlloc, VirtualFree and ExitProcess of the captured units are
;;   redirected, so destroy releases every reservation and a Lisp exit
;;   returns a status instead of ending the host;
;; - the embedded cold image is read from the DLL file itself.  It is read
;;   into VirtualAlloc'ed memory and relocated, not mapped.

;;; Code:

(require 'nelisp-library)
(require 'nelisp-library-windows)
(require 'nelisp-runtime-library)
(require 'nelisp-static-linker)

(declare-function nelisp-link-units-pe32 "nelisp-static-linker")
(declare-function nelisp-link-units-pe32-dll "nelisp-static-linker")
(declare-function nelisp-native-pe-symbols-append "nelisp-native-pe-symbols")
(declare-function nelisp-standalone--stamp-build-digest "nelisp-standalone-build")
(defvar nelisp-standalone--build-digest-marker)

(defconst nelisp-library-runtime-windows--stack-size #x4000000
  "Bytes of the private stack of one runtime.")

(defconst nelisp-library-runtime-windows--switch-code
  '(
    #x48 #x89 #x19 #x48 #x89 #x69 #x08 #x48 #x89 #x71 #x10 #x48 #x89 #x79 #x18
    #x4c #x89 #x61 #x20 #x4c #x89 #x69 #x28 #x4c #x89 #x71 #x30 #x4c #x89 #x79
    #x38 #x48 #x8d #x44 #x24 #x08 #x48 #x89 #x41 #x40 #x48 #x8b #x04 #x24 #x48
    #x89 #x41 #x48 #x31 #xc0 #xc3 #x48 #x8b #x19 #x48 #x8b #x69 #x08 #x48 #x8b
    #x71 #x10 #x48 #x8b #x79 #x18 #x4c #x8b #x61 #x20 #x4c #x8b #x69 #x28 #x4c
    #x8b #x71 #x30 #x4c #x8b #x79 #x38 #x48 #x8b #x61 #x40 #x89 #xd0 #xff #x61
    #x48 #x55 #x48 #x89 #xe5 #x53 #x56 #x57 #x41 #x54 #x41 #x55 #x41 #x56 #x41
    #x57 #x48 #x81 #xec #xa8 #x00 #x00 #x00 #x0f #x29 #x34 #x24 #x0f #x29 #x7c
    #x24 #x10 #x44 #x0f #x29 #x44 #x24 #x20 #x44 #x0f #x29 #x4c #x24 #x30 #x44
    #x0f #x29 #x54 #x24 #x40 #x44 #x0f #x29 #x5c #x24 #x50 #x44 #x0f #x29 #x64
    #x24 #x60 #x44 #x0f #x29 #x6c #x24 #x70 #x44 #x0f #x29 #xb4 #x24 #x80 #x00
    #x00 #x00 #x44 #x0f #x29 #xbc #x24 #x90 #x00 #x00 #x00 #x4c #x8b #x55 #x30
    #x4c #x8b #x25 #x00 #x00 #x00 #x00 #x4d #x85 #xe4 #x0f #x84 #x9e #x00 #x00
    #x00 #x4c #x8b #x35 #x00 #x00 #x00 #x00 #x4d #x85 #xf6 #x74 #x0f #x65 #x44
    #x3b #x34 #x25 #x48 #x00 #x00 #x00 #x0f #x85 #x83 #x00 #x00 #x00 #x48 #x3b
    #x25 #x00 #x00 #x00 #x00 #x72 #x05 #x4c #x39 #xe4 #x72 #x75 #x65 #x4c #x8b
    #x2c #x25 #x08 #x00 #x00 #x00 #x65 #x4c #x8b #x34 #x25 #x10 #x00 #x00 #x00
    #x65 #x4c #x8b #x3c #x25 #x78 #x14 #x00 #x00 #x65 #x4c #x89 #x24 #x25 #x08
    #x00 #x00 #x00 #x48 #x8b #x1d #x00 #x00 #x00 #x00 #x65 #x48 #x89 #x1c #x25
    #x10 #x00 #x00 #x00 #x48 #x8b #x1d #x00 #x00 #x00 #x00 #x65 #x48 #x89 #x1c
    #x25 #x78 #x14 #x00 #x00 #x48 #x89 #xe3 #x4c #x89 #xe4 #x48 #x83 #xec #x30
    #x4c #x89 #x54 #x24 #x20 #xff #xd0 #x48 #x89 #xdc #x65 #x4c #x89 #x2c #x25
    #x08 #x00 #x00 #x00 #x65 #x4c #x89 #x34 #x25 #x10 #x00 #x00 #x00 #x65 #x4c
    #x89 #x3c #x25 #x78 #x14 #x00 #x00 #xeb #x0f #x48 #x83 #xec #x30 #x4c #x89
    #x54 #x24 #x20 #xff #xd0 #x48 #x83 #xc4 #x30 #x0f #x28 #x34 #x24 #x0f #x28
    #x7c #x24 #x10 #x44 #x0f #x28 #x44 #x24 #x20 #x44 #x0f #x28 #x4c #x24 #x30
    #x44 #x0f #x28 #x54 #x24 #x40 #x44 #x0f #x28 #x5c #x24 #x50 #x44 #x0f #x28
    #x64 #x24 #x60 #x44 #x0f #x28 #x6c #x24 #x70 #x44 #x0f #x28 #xb4 #x24 #x80
    #x00 #x00 #x00 #x44 #x0f #x28 #xbc #x24 #x90 #x00 #x00 #x00 #x48 #x81 #xc4
    #xa8 #x00 #x00 #x00 #x41 #x5f #x41 #x5e #x41 #x5d #x41 #x5c #x5f #x5e #x5b
    #x5d #xc3 #x90 #x90 #x90 #x90 #x90 #x90 #x90 #x90 #x90 #x90 #x90 #x90)
  "Machine code of nl_win_setjmp, nl_win_longjmp and nl_win_switch.
Assembled once from test/runtime-library-windows-switch.s.")

(defun nelisp-library-runtime-windows--switch-unit ()
  "Return the link unit of the hand-written stack switch and jump code."
  (list :name "nl_win_switch.o"
        :sections (list (cons 'text (apply #'unibyte-string
                                           nelisp-library-runtime-windows--switch-code)))
        :symbols (cl-loop for (name offset end) in
                          '(("nl_win_setjmp" 0 #x33) ("nl_win_longjmp" #x33 #x5b)
                            ("nl_win_switch" #x5b nil))
                          collect (list :name name :value offset
                                        :size (- (or end (length nelisp-library-runtime-windows--switch-code))
                                                 offset)
                                        :section 'text :bind 'global :type 'func))
        :relocs (cl-loop for (offset name) in
                         '((#xb7 "nl_win_stack_top") (#xc7 "nl_win_owner_cell")
                           (#xe2 "nl_win_stack_low") (#x114 "nl_win_stack_limit")
                           (#x124 "nl_win_stack_low"))
                         collect (list :offset offset :type 'pc32 :symbol name
                                       :addend 0 :section 'text))))

(defun nelisp-library-runtime-windows--stub-unit (name target &optional float)
  "Return public entry NAME, which runs TARGET on the private stack.
FLOAT moves the second argument, a double, from xmm1 to rdx first."
  (let* ((prefix (when float (list #x66 #x48 #x0f #x7e #xca)))
         (bytes (append prefix (list #x48 #x8d #x05 0 0 0 0 #xe9 0 0 0 0)))
         (lea (+ (length prefix) 3)))
    (list :name (concat name ".o")
          :sections (list (cons 'text (apply #'unibyte-string bytes)))
          :symbols (list (list :name name :value 0 :size (length bytes)
                               :section 'text :bind 'global :type 'func))
          :relocs (list (list :offset lea :type 'pc32 :symbol target :addend 0 :section 'text)
                        (list :offset (+ lea 5) :type 'pc32 :symbol "nl_win_switch"
                              :addend 0 :section 'text)))))

(defun nelisp-library-runtime-windows--os-forms (image-size)
  "Return the Windows replacements of the operating system forms.
IMAGE-SIZE is the size of the embedded cold image."
  `((data-blob nl_win_module ,(make-list 8 0) bss)
    (data-blob nl_win_header ,(make-list 128 0) bss)
    (data-blob nl_win_logtext ,(make-list 16 0) bss)
    (data-blob nl_win_written ,(make-list 8 0) bss)
    (defun nl_library_replace_nl_boot_application_origin ()
      (heap-read-u64 (data-addr nl_library_control) 96))
    (defun nl_library_track (base size)
      (let ((i 0) (table (data-addr nl_library_mappings)))
        (seq
         (while (and (< i 4096) (/= (heap-read-u64 table (* i 16)) 0)) (setq i (+ i 1)))
         (if (< i 4096)
             (seq (ptr-write-u64 table (* i 16) base)
                  (ptr-write-u64 table (+ (* i 16) 8) size))
           0)
         base)))
    (defun nl_library_VirtualAlloc (addr size type protect)
      (let ((p (extern-call VirtualAlloc addr size type protect)))
        (seq (if (and (/= p 0) (/= (logand type 8192) 0)) (nl_library_track p size) 0) p)))
    (defun nl_library_VirtualFree (base size type)
      (let ((i 0) (table (data-addr nl_library_mappings)))
        (seq
         (if (/= (logand type 32768) 0)
             (seq (while (and (< i 4096) (/= (heap-read-u64 table (* i 16)) base)) (setq i (+ i 1)))
                  (if (< i 4096) (ptr-write-u64 table (* i 16) 0) 0))
           0)
         (extern-call VirtualFree base size type))))
    (defun nl_library_ExitProcess (code)
      (seq (extern-call nl_win_longjmp (data-addr nl_library_jump) (if (= code 88) 7 3)) 0))
    (defun nl_win_write (bytes size)
      (seq (extern-call WriteFile (extern-call GetStdHandle 4294967285) bytes size
                        (data-addr nl_win_written) 0)
           (heap-read-u32 (data-addr nl_win_written) 0)))
    (defun nl_library_file_open ()
      (let* ((addr (data-addr nl_library_image))
             (cell (data-addr nl_win_module)))
        (if (= (extern-call GetModuleHandleExW 6 addr cell) 0) -1
          (let* ((base (heap-read-u64 cell 0))
                 (pe (+ base (heap-read-u32 base 60)))
                 (count (logand (heap-read-u32 pe 6) 65535))
                 (opt (logand (heap-read-u32 pe 20) 65535))
                 (sec (+ pe (+ 24 opt)))
                 (rva (- addr base))
                 (off -1))
            (seq
             (while (> count 0)
               (let ((va (heap-read-u32 sec 12))
                     (len (heap-read-u32 sec 16))
                     (raw (heap-read-u32 sec 20)))
                 (seq
                  (if (and (>= rva va) (<= (+ rva ,image-size) (+ va len)))
                      (setq off (+ raw (- rva va))) 0)
                  (setq sec (+ sec 40))
                  (setq count (- count 1)))))
             (if (< off 0) -1 (nl_win_open_image base off)))))))
    (defun nl_win_open_image (base off)
      (let ((path (extern-call VirtualAlloc 0 65536 12288 4)))
        (if (= path 0) -1
          (let* ((n (extern-call GetModuleFileNameW base path 32760))
                 (h (if (or (<= n 0) (>= n 32760)) -1
                      (extern-call CreateFileW path 2147483648 5 0 3 128 0))))
            (seq
             (extern-call VirtualFree path 0 32768)
             (if (< h 0) -1
               (if (= (extern-call SetFilePointerEx h off 0 0) 0)
                   (seq (extern-call CloseHandle h) -1)
                 (seq (ptr-write-u64 (data-addr nl_library_control) 96 off)
                      (ptr-write-u64 (data-addr nl_float_state) 112 off)
                      (ptr-write-u64 (data-addr nl_float_state) 120 ,image-size)
                      h))))))))
    (defun nl_library_embed_open () (nl_library_file_open))
    (defun nl_library_replace_nl_boot_image_open_pinned (path) (nl_library_file_open))
    (defun nl_library_log (level bytes size)
      (let ((ctl (data-addr nl_library_control))
            (text (data-addr nl_win_logtext)))
        (seq (if (= (heap-read-u64 ctl 56) 0) 0
               (seq (ptr-write-u64 text 0 bytes)
                    (ptr-write-u64 text 8 size)
                    (call-ptr (heap-read-u64 ctl 56) (heap-read-u64 ctl 64) level text)))
             size)))
    (defun nl_library_reset ()
      (let ((i 0) (table (data-addr nl_library_mappings)) (ctl (data-addr nl_library_control)))
        (seq
         (nl_library_clear_error)
         (nl_library_release_os)
         (if (>= (heap-read-u64 ctl 40) 0) (extern-call CloseHandle (heap-read-u64 ctl 40)) 0)
         (while (< i 4096)
           (let ((p (heap-read-u64 table (* i 16))))
             (seq (if (= p 0) 0 (extern-call VirtualFree p 0 32768))
                  (ptr-write-u64 table (* i 16) 0)
                  (setq i (+ i 1)))))
         (extern-call memset (data-addr nl_library_bss_start) 0
                      (- (data-addr nl_library_bss_end) (data-addr nl_library_bss_start)))
         (ptr-write-u64 ctl 8 0) (ptr-write-u64 ctl 16 0)
         (ptr-write-u64 ctl 24 0) (ptr-write-u64 ctl 40 -1)
         (ptr-write-u64 ctl 136 0) (ptr-write-u64 ctl 96 0) (ptr-write-u64 ctl 56 0)
         (ptr-write-u64 ctl 64 0) (ptr-write-u64 ctl 0 0)
         0)))
    ;; Public entries with Win64 argument passing and the private stack.
    (defun nl_win_stack_free ()
      (let ((low (heap-read-u64 (data-addr nl_win_stack_low) 0)))
        (seq (if (= low 0) 0 (extern-call VirtualFree low 0 32768))
             (ptr-write-u64 (data-addr nl_win_stack_top) 0 0)
             (ptr-write-u64 (data-addr nl_win_stack_limit) 0 0)
             (ptr-write-u64 (data-addr nl_win_stack_low) 0 0)
             0)))
    (defun nl_win_stack_alloc ()
      (let ((p (extern-call VirtualAlloc 0 ,nelisp-library-runtime-windows--stack-size 12288 4)))
        (if (= p 0) 0
          (seq (extern-call VirtualProtect p 4096 1 (data-addr nl_win_written))
               (ptr-write-u64 (data-addr nl_win_stack_low) 0 p)
               (ptr-write-u64 (data-addr nl_win_stack_limit) 0 (+ p 4096))
               (ptr-write-u64 (data-addr nl_win_stack_top) 0
                              (+ p ,nelisp-library-runtime-windows--stack-size))
               1))))
    (defun nl_win_create (options out)
      (if (= out 0) 6
        (seq
         (ptr-write-u64 out 0 0)
         (if (/= (heap-read-u64 (data-addr nl_library_control) 0) 0) 4
           (if (and (= (heap-read-u64 (data-addr nl_win_stack_top) 0) 0)
                    (= (nl_win_stack_alloc) 0))
               7
             (let ((rc (extern-call nl_win_sw_create options out)))
               (seq (if (and (/= rc 0) (/= rc 4)) (nl_win_stack_free) 0) rc)))))))
    (defun nl_win_destroy (rt)
      (let ((rc (extern-call nl_win_sw_destroy rt)))
        (seq (if (= rc 0) (nl_win_stack_free) 0) rc)))
    (defun nl_win_make_string (rt text out)
      (if (= text 0) 6
        (nl_library_make_string rt (heap-read-u64 text 0) (heap-read-u64 text 8) out)))
    (defun nl_win_get_integer (rt value out)
      (if (= value 0) 6
        (nl_library_get_integer rt (heap-read-u64 value 0) (heap-read-u64 value 8) out)))
    (defun nl_win_get_float (rt value out)
      (if (= value 0) 6
        (nl_library_get_float rt (heap-read-u64 value 0) (heap-read-u64 value 8) out)))
    (defun nl_win_get_string (rt value buffer size)
      (if (= value 0) 6
        (nl_library_get_string rt (heap-read-u64 value 0) (heap-read-u64 value 8) buffer size)))
    (defun nl_win_release (rt value)
      (if (= value 0) 6
        (nl_library_release rt (heap-read-u64 value 0) (heap-read-u64 value 8))))))

(defun nelisp-library-runtime-windows--walk (form image-base)
  "Rewrite the Linux operating system calls in FORM for Windows.
IMAGE-BASE is where the reader's static data begins."
  (cond
   ((not (consp form)) form)
   ((equal form '(syscall-direct 186 0 0 0 0 0 0)) '(extern-call GetCurrentThreadId))
   ((equal form '(syscall-direct 39 0 0 0 0 0 0)) 0)
   ((and (eq (car form) 'syscall-direct) (eq (nth 1 form) 1) (eq (nth 2 form) 1))
    (list 'nl_win_write (nth 3 form) (nth 4 form)))
   ((and (eq (car form) 'syscall-direct) (eq (nth 1 form) 3))
    (list 'extern-call 'CloseHandle
          (nelisp-library-runtime-windows--walk (nth 2 form) image-base)))
   ((eq (car form) 'syscall-direct) (error "Unported system call: %S" form))
   ((and (eq (car form) 'extern-call) (memq (nth 1 form) '(_setjmp longjmp)))
    (append (list 'extern-call (if (eq (nth 1 form) '_setjmp) 'nl_win_setjmp 'nl_win_longjmp))
            (nelisp-library-runtime-windows--walk (cddr form) image-base)))
   ((equal form '(>= tgt 4194304)) (list '>= 'tgt image-base))
   ((proper-list-p form)
    (mapcar (lambda (item) (nelisp-library-runtime-windows--walk item image-base)) form))
   (t form)))

(defconst nelisp-library-runtime-windows--linux-only
  (append
   (mapcar #'cadr (nelisp-library-runtime-resources-forms))
   '(nl_library_backing_matches nl_library_file_open nl_library_embed_open
    nl_library_memfd_open nl_library_track nl_library_replace_nl_os_alloc_chunk
    nl_library_replace_nl_os_alloc_fixed nl_library_replace_nl_os_free_chunk
    nl_library_replace_nl_intern_region_init nl_library_replace_nl_cold_move_intern
    nl_library_replace_nl_cold_open nl_library_replace_nl_boot_application_origin
    nl_library_replace_nl_cold_extent nl_library_replace_nl_cold_force_reloc_p
    nl_library_log nl_library_reset
    nl_library_memfd_name nl_library_proc_exe nl_library_proc_maps
    nl_library_read_mode nl_library_maps_format))
  "Names of the Linux forms which have no place in the Windows product.")

(defun nelisp-library-runtime-windows--boot-call (form boot)
  "In FORM, give BOOT the scratch form of the image path.
A negative path makes the reader use the header which it cached there."
  (cond ((not (consp form)) form)
        ((equal form (list boot 1))
         (list boot '(- 0 (- (data-addr nl_win_header) 67712))))
        ((proper-list-p form)
         (mapcar (lambda (item) (nelisp-library-runtime-windows--boot-call item boot)) form))
        (t form)))

(cl-defun nelisp-library-runtime-windows--product-unit
    (product image-size image-span app-size static-map exports static-end
             trailer-offset image-base &optional collector-path)
  "Compile the Windows private entry points of PRODUCT.
The other arguments are those of the Linux forms; IMAGE-BASE is added."
  (let* ((forms (nelisp-library-runtime--product-forms
                 product image-size image-span app-size static-map exports static-end
                 trailer-offset collector-path))
         (boot (intern (concat product "_boot")))
         (kept (cl-remove-if
                (lambda (form)
                  (and (memq (car-safe form) '(defun data-blob))
                       (memq (nth 1 form) nelisp-library-runtime-windows--linux-only)))
                (cdr forms)))
         (all (mapcar (lambda (form)
                        (nelisp-library-runtime-windows--walk
                         (if (eq (nth 1 form) 'nl_library_create_start)
                             (nelisp-library-runtime-windows--boot-call form boot)
                           form)
                         image-base))
                      (append kept (nelisp-library-runtime-windows--os-forms image-size)
                              (nelisp-library-runtime-resources-windows-forms)))))
    (let ((unit (nelisp-link-unit-from-aot
                 "runtime-product.o"
                 (nelisp-aot-compile-to-link-unit (cons 'seq all) :arch 'x86_64 :format 'coff))))
      ;; The hand-written switch reads the owner thread from this cell.
      ;; The compiler gives the cell a private name, so publish an alias.
      (let ((cell (cl-find-if (lambda (s) (string-suffix-p "_nl_library_control"
                                                           (plist-get s :name)))
                              (plist-get unit :symbols))))
        (unless cell (error "The control cell is missing"))
        (plist-put unit :symbols
                   (cons (plist-put (plist-put (plist-put (copy-sequence cell) :aot-local nil) :name "nl_win_owner_cell")
                                    :bind 'global)
                         (plist-get unit :symbols))))
      unit)))

(defun nelisp-library-runtime-windows--rename-imports (units)
  "Redirect the memory and exit imports of copied UNITS to the library."
  (let ((map (append nelisp-library-runtime-resources-windows-imports
                     '(("VirtualAlloc" . "nl_library_VirtualAlloc")
                       ("VirtualFree" . "nl_library_VirtualFree")
                       ("ExitProcess" . "nl_library_ExitProcess")))))
    (dolist (unit units units)
      (plist-put unit :relocs
                 (mapcar (lambda (reloc)
                           (let ((new (cdr (assoc (plist-get reloc :symbol) map))))
                             (if new (plist-put (copy-sequence reloc) :symbol new) reloc)))
                         (plist-get unit :relocs))))))

(defun nelisp-library-runtime-windows--imports (imports extra)
  "Return IMPORTS, the (DLL FUNCTION...) list of the reader, plus EXTRA."
  (let ((result (mapcar #'copy-sequence imports))
        (have (cl-loop for g in imports append (cdr g))))
    (setq extra (cl-loop for g in extra
                         for names = (cl-remove-if (lambda (n) (member n have)) (cdr g))
                         when names collect (cons (car g) names)))
    (dolist (group extra result)
      (let ((old (cl-find (downcase (car group)) result
                          :key (lambda (g) (downcase (car g))) :test #'equal)))
        (if old
            (dolist (name (cdr group))
              (unless (member name (cdr old)) (nconc old (list name))))
          (setq result (append result (list (copy-sequence group)))))))))

(defconst nelisp-library-runtime-windows--extra-imports
  '(("KERNEL32.dll" "VirtualAlloc" "VirtualFree" "VirtualProtect" "ExitProcess"
     "GetCurrentThreadId" "CreateFileW" "SetFilePointerEx" "CloseHandle"
     "GetModuleHandleExW" "GetModuleFileNameW" "GetStdHandle" "WriteFile"
     "CreatePipe" "CreateProcessW" "DuplicateHandle" "TerminateProcess" "WaitForSingleObject"
     "FindFirstFileW" "FindClose")
    ("WS2_32.dll" "socket" "accept" "closesocket")
    ("msvcrt.dll" "malloc" "free" "memcpy" "memset" "strlen" "strcmp"))
  "Imports of the private entry points.")

(defun nelisp-library-runtime-windows--data (name bytes &optional section)
  "Return a unit holding data symbol NAME with BYTES in SECTION (default bss)."
  (nelisp-library-runtime--data-unit name bytes (or section 'bss)))

(defun nelisp-library-runtime-windows--entry-units ()
  "Return the stack switch and its three data cells."
  (cons (nelisp-library-runtime-windows--switch-unit)
        (mapcar (lambda (name) (nelisp-library-runtime-windows--data name 8))
                '("nl_win_stack_top" "nl_win_stack_limit" "nl_win_stack_low"))))

(defun nelisp-library-runtime-windows--link-stock (file units imports options)
  "Link the reader UNITS to FILE, returning its stamped bytes and symbols."
  (require 'nelisp-native-pe-symbols)
  (let ((original (symbol-function 'nelisp-native-pe-symbols-append))
        symtab)
    (cl-letf (((symbol-function 'nelisp-native-pe-symbols-append)
               (lambda (path table)
                 (setq symtab table)
                 (funcall original path table))))
      (nelisp-link-units-pe32 file units "_start" imports options))
    (nelisp-standalone--stamp-build-digest file)
    (cons (nelisp-library-runtime--read-bytes file) symtab)))

(defun nelisp-library-runtime-windows--symbol-list (symtab)
  "Return SYMTAB as an address-sorted (ADDRESS . NAME) list."
  (let (symbols)
    (maphash (lambda (name entry)
               (push (cons (plist-get entry :value) name) symbols))
             symtab)
    (sort symbols (lambda (a b) (< (car a) (car b))))))

(defun nelisp-library-runtime-windows--collect
    (units imports options end image-path image marker digest runner directory)
  "Walk the static fields of IMAGE with a private helper run by RUNNER."
  (let* ((helper (expand-file-name "collector.exe" directory))
         (stderr-file (expand-file-name "collector.stderr" directory))
         (prepared (nelisp-library-runtime-windows--rename-imports
                    (nelisp-library-runtime--replace-units
                     units (list "nl_fa_field_kind") marker digest)))
         (code (nelisp-library-runtime-windows--product-unit
                "collector" 1 (nelisp-library-runtime--u64 image 8) 0
                (list (list 0 'nl_empty_vector 0)) (list "unused") end 0
                nelisp-link--pe-image-base image-path))
         (entry (list :name "nl_library_collect_start.o"
                      :sections (list (cons 'text (unibyte-string
                                                   #x48 #x83 #xec #x28 #xe8 0 0 0 0
                                                   #x89 #xc1 #xe8 0 0 0 0 #xcc)))
                      :symbols (list (list :name "nl_library_collect_start" :value 0 :size 17
                                           :section 'text :bind 'global :type 'func))
                      :relocs (list (list :offset 5 :type 'pc32 :symbol "nl_library_collect_main"
                                          :addend 0 :section 'text)
                                    (list :offset 12 :type 'pc32 :symbol "ExitProcess"
                                          :addend 0 :section 'text))))
         (all (append (list (nelisp-library-runtime-windows--data "nl_library_bss_start" 8))
                      prepared
                      (list (nelisp-library-runtime-windows--data "nl_library_bss_end" 8)
                            code entry
                            (nelisp-library-runtime-windows--data "nl_library_image" (unibyte-string 0) 'rodata)
                            (nelisp-library-runtime-windows--data "nl_library_app" (unibyte-string 0) 'rodata)
                            (nelisp-library-runtime-windows--stub-unit "nl_win_sw_create" "nl_library_create")
                            (nelisp-library-runtime-windows--stub-unit "nl_win_sw_destroy" "nl_library_destroy"))
                      (nelisp-library-runtime-windows--entry-units))))
    (dolist (unit prepared)
      (when (plist-member unit :layout-residue)
        (plist-put unit :layout-residue nil)))
    (nelisp-link-units-pe32 helper all "nl_library_collect_start"
                            (nelisp-library-runtime-windows--imports
                             imports nelisp-library-runtime-windows--extra-imports)
                            options)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (let* ((coding-system-for-read 'binary)
             (status (call-process runner nil (list t stderr-file) nil helper)))
        (unless (eql status 0)
          (error "Static image collector failed (%s): %s" status
                 (with-temp-buffer (insert-file-contents stderr-file nil 0 1000) (buffer-string))))
        (let ((bytes (buffer-string)) targets)
          (unless (= (% (length bytes) 16) 0) (error "Truncated static image collector output"))
          (cl-loop for off from 0 below (length bytes) by 16 do
                   (let* ((field (nelisp-library-runtime--u64 bytes off))
                          (tagged (nelisp-library-runtime--u64 bytes (+ off 8)))
                          (target (logand tagged -8)))
                     (unless (and (>= target nelisp-link--pe-image-base) (< target end))
                       (error "Invalid static image collector target 0x%x" target))
                     (push (list field target (logand tagged 7)) targets)))
          (message "Collected %d static image fields" (length targets))
          (delete-dups targets))))))

;;;###autoload
(defun nelisp-library-runtime-build-windows
    (product version units imports options executable image-path app exports output runner)
  "Build PRODUCT's Win64 runtime DLL from captured native UNITS.
IMPORTS and OPTIONS are what the reader passed to the PE linker.  EXECUTABLE
and IMAGE-PATH are the matching stock reader and its cold image, APP the
application source, EXPORTS the callable Lisp function names and OUTPUT the
package directory.  RUNNER runs the private image walker (\"wine\" on a
Linux host).  Writes PRODUCT-1.dll, libPRODUCT.dll.a, PRODUCT.lib,
PRODUCT.def, PRODUCT.h and PRODUCT.pc."
  (require 'nelisp-standalone-build)
  (require 'nelisp-intern-layout)
  (nelisp-library-runtime--validate-product product)
  (unless (and (consp exports)
               (cl-every (lambda (name) (and (stringp name) (not (string-empty-p name))
                                             (not (string-search (string 0) name))))
                         exports))
    (error "Expected a nonempty list of exported Lisp function names"))
  (when (multibyte-string-p app) (setq app (encode-coding-string app 'utf-8)))
  (let* ((image (nelisp-library-runtime--read-bytes image-path))
         (stock-bytes (nelisp-library-runtime--read-bytes executable))
         (marker nelisp-standalone--build-digest-marker)
         (pos (or (string-search marker stock-bytes) (error "Stock digest missing")))
         (digest-start (+ pos (length marker)))
         (digest (substring stock-bytes digest-start (+ digest-start 32)))
         (trailer-offset (nelisp-library-runtime--image-trailer-offset image digest 4))
         (scratch (make-temp-file "nl-runtime-library-" t)))
    (unwind-protect
        (let* ((check (nelisp-library-runtime-windows--link-stock
                       (expand-file-name "stock-check.exe" scratch) units imports options))
               (symbols (nelisp-library-runtime-windows--symbol-list (cdr check)))
               (end (+ 8 (or (car (rassoc "nl_empty_vector" symbols))
                             (error "Missing static range boundary"))))
               (targets (progn
                          (unless (equal (car check) stock-bytes)
                            (error "Captured native units disagree with matching executable"))
                          (message "Matching executable verified")
                          (nelisp-library-runtime-windows--collect
                           units imports options end (expand-file-name image-path) image marker
                           digest runner scratch)))
               (map (nelisp-library-runtime--resolve-map targets symbols units))
               (prepared (nelisp-library-runtime-windows--rename-imports
                          (nelisp-library-runtime--replace-units
                           units (list "nl_fa_field_kind" "nl_os_alloc_fail" "nl_os_exit_process"
                                       "nl_boot_image_open_pinned" "nl_boot_application_origin"
                                       "nl_os_write_stdout" "nl_os_write_stderr"
                                       "nl_cold_diag_bad_header" "nl_cold_diag_bad_reloc"
                                       "nl_cold_diag_bad_intern" "nl_cold_diag_bad_digest")
                           marker digest)))
               (code (nelisp-library-runtime-windows--product-unit
                      product (length image) (nelisp-library-runtime--u64 image 8) (length app)
                      map exports end trailer-offset nelisp-link--pe-image-base))
               (abi (nelisp-library-runtime-abi-unit
                     product
                     '((create . "nl_win_create") (call . "nl_win_s_call")
                       (destroy . "nl_win_destroy") (make_integer . "nl_win_s_make_integer")
                       (make_float . "nl_win_s_make_float") (make_string . "nl_win_s_make_string")
                       (get_integer . "nl_win_s_get_integer") (get_float . "nl_win_s_get_float")
                       (get_string . "nl_win_s_get_string") (release . "nl_win_s_release")
                       (last_error . "nl_win_s_last_error"))
                     'coff))
               (stubs (append
                       (mapcar (lambda (pair)
                                 (nelisp-library-runtime-windows--stub-unit (car pair) (cdr pair)))
                               '(("nl_win_sw_create" . "nl_library_create")
                                 ("nl_win_sw_destroy" . "nl_library_destroy")
                                 ("nl_win_s_call" . "nl_library_call")
                                 ("nl_win_s_make_integer" . "nl_library_make_integer")
                                 ("nl_win_s_make_string" . "nl_win_make_string")
                                 ("nl_win_s_get_integer" . "nl_win_get_integer")
                                 ("nl_win_s_get_float" . "nl_win_get_float")
                                 ("nl_win_s_get_string" . "nl_win_get_string")
                                 ("nl_win_s_release" . "nl_win_release")
                                 ("nl_win_s_last_error" . "nl_library_last_error")))
                       (list (nelisp-library-runtime-windows--stub-unit
                              "nl_win_s_make_float" "nl_library_make_float_bits" t))))
               (all (append (list (nelisp-library-runtime-windows--data "nl_library_image" image 'rodata)
                                  (nelisp-library-runtime-windows--data "nl_library_app" app 'rodata)
                                  (nelisp-library-runtime-windows--data "nl_library_bss_start" 8))
                            prepared
                            (list (nelisp-library-runtime-windows--data "nl_library_bss_end" 8)
                                  code abi)
                            (nelisp-library-runtime-windows--entry-units)
                            stubs)))
          (message "Static image targets: %d" (length map))
          (nelisp-library-runtime-windows--write
           product version all output
           (nelisp-library-runtime-windows--imports
            imports nelisp-library-runtime-windows--extra-imports)))
      (delete-directory scratch t))))

(defun nelisp-library-runtime-windows--write (product version units directory imports)
  "Link UNITS as PRODUCT-1.dll in DIRECTORY with import libraries and header."
  (unless (string-match-p "\\`[0-9]+\\(?:\\.[0-9]+\\)*\\'" version)
    (error "Invalid runtime product version: %s" version))
  (let* ((dll (concat product "-1.dll"))
         (accessor (concat product "_runtime"))
         (destination (file-name-as-directory (expand-file-name directory)))
         (path (lambda (name) (concat destination name))))
    (make-directory destination t)
    (nelisp-link-units-pe32-dll (funcall path dll) units (list accessor) imports
                                (list :dll-name dll))
    (nelisp-coff-write-file (funcall path (concat product ".def"))
                            (nelisp-coff-module-definition dll (list accessor)))
    (let ((bytes (nelisp-coff-import-library-bytes dll (list accessor))))
      (nelisp-coff-write-file (funcall path (concat product ".lib")) bytes)
      (nelisp-coff-write-file (funcall path (concat "lib" product ".dll.a")) bytes))
    (with-temp-file (funcall path (concat product ".h"))
      (insert (nelisp-library-runtime-header product)))
    (with-temp-file (funcall path (concat product ".pc"))
      (insert (nelisp-library-pkg-config-text
               product version '("${pcfiledir}" "${prefix}" "${prefix}")
               (concat "-L${libdir} -l" product) nil)))
    (funcall path dll)))

(provide 'nelisp-runtime-library-windows)

;;; nelisp-runtime-library-windows.el ends here
