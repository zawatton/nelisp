;;; nelisp-signal-compiler.el --- Closed signal-safe native entry -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

(require 'cl-lib)
(require 'nelisp-aot-compiler)
(require 'nelisp-asm-x86_64)

(defun nelisp-signal-compiler--local-p (name)
  (and (symbolp name) name (not (eq name t)) (not (keywordp name))
       (not (string-prefix-p "&" (symbol-name name)))))

(defun nelisp-signal-compiler--check (form locals)
  "Reject everything outside the closed raw integer subset in FORM.
LOCALS is the lexical scope.  No macro expansion or general Lisp call is legal."
  (cond
   ((integerp form)
    (unless (<= (- (ash 1 63)) form (1- (ash 1 63)))
      (error "Signal integer outside i64: %S" form)))
   ((symbolp form)
    (unless (memq form locals) (error "Signal unbound local: %S" form)))
   ((not (proper-list-p form)) (error "Signal malformed form: %S" form))
   ((eq (car form) 'let*)
    (unless (and (= (length form) 3) (proper-list-p (nth 1 form)))
      (error "Signal malformed let*"))
    (let ((scope locals))
      (dolist (binding (nth 1 form))
        (unless (and (proper-list-p binding) (= (length binding) 2)
                     (nelisp-signal-compiler--local-p (car binding)))
          (error "Signal malformed binding: %S" binding))
        (nelisp-signal-compiler--check (cadr binding) scope)
        (push (car binding) scope))
      (nelisp-signal-compiler--check (nth 2 form) scope)))
   ((eq (car form) 'setq)
    (unless (and (= (length form) 3) (memq (nth 1 form) locals))
      (error "Signal assignment must name a local"))
    (nelisp-signal-compiler--check (nth 2 form) locals))
   (t
    (let* ((op (car form)) (args (cdr form))
           (arity (cdr (assq op '((if . 3) (+ . 2) (- . 2) (* . 2)
                                 (logand . 2) (logior . 2) (shl . 2) (sar . 2)
                                 (= . 2) (< . 2) (>= . 2)
                                 (ptr-read-u64 . 2) (ptr-read-u32 . 2)
                                 (ptr-write-u64 . 3) (atomic-or-u64 . 2) (atomic-fetch-add . 2))))))
      (cond
       ((eq op 'seq) (unless args (error "Empty signal seq")))
       ((eq op 'syscall-direct)
        ;; mmap, allocators, Lisp gateways and arbitrary syscalls are forbidden.
        (unless (and (= (length args) 7)
                     (memq (car args) '(10 13 14 39 186 231 234)))
          (error "Signal syscall outside allowlist: %S" form)))
       ((not (and arity (= (length args) arity)))
        (error "Signal form outside allowlist: %S" op)))
      (dolist (arg args) (nelisp-signal-compiler--check arg locals))))))

(defun nelisp-signal-compiler--lower (form)
  "Lower the one signal-only atomic OR to an inline CAS retry loop.
This introduces no reader primitive and admits no caller-supplied loop."
  (if (not (consp form)) form
    (if (eq (car form) 'atomic-or-u64)
        (let ((ptr (make-symbol "ptr")) (bits (make-symbol "bits"))
              (old (make-symbol "old")) (done (make-symbol "done")))
          `(let* ((,ptr ,(cadr form)) (,bits ,(caddr form)) (,old 0) (,done 0))
             (seq (while (= ,done 0)
                    (seq (setq ,old (ptr-read-u64 ,ptr 0))
                         (setq ,done (atomic-compare-exchange ,ptr ,old (logior ,old ,bits))))) 0)))
      (mapcar #'nelisp-signal-compiler--lower form))))

(defun nelisp-signal-compile (params body)
  "Compile a closed BODY to a SysV x86-64 integer leaf entry.
PARAMS names up to six raw i64 arguments.  Compilation is a host operation;
none of its allocations occur in the emitted handler.  No reader native added."
  (unless (and (proper-list-p params) (<= (length params) 6)
               (cl-every #'nelisp-signal-compiler--local-p params)
               (= (length params) (length (delete-dups (copy-sequence params)))))
    (error "Invalid signal parameters"))
  (nelisp-signal-compiler--check body params)
  (let* ((nelisp-aot-compiler--runtime-entry-params nil)
         (unit (nelisp-aot-compile-to-link-unit
                `(defun nl_signal_entry ,params ,(nelisp-signal-compiler--lower body)) :arch 'x86_64 :format 'elf))
         (definition (car (plist-get unit :defuns))))
    ;; Metadata rodata is not referenced by text. No relocation/import or writable
    ;; data is permitted, even if a future general compiler starts adding one.
    (when (or (plist-get unit :relocs) (plist-get unit :extern-symbols)
              (> (length (plist-get unit :data)) 0)
              (> (or (plist-get unit :bss-size) 0) 0)
              (/= (length (plist-get unit :defuns)) 1))
      (error "Signal entry is not a closed leaf unit"))
    (substring (plist-get unit :text) (plist-get definition :offset)
               (+ (plist-get definition :offset) (plist-get definition :size)))))

(defun nelisp-signal-restorer-bytes ()
  "Emit a naked Linux x86-64 rt_sigreturn; no function emitter/prologue."
  (let ((buf (nelisp-asm-x86_64-make-buffer 'sysv)))
    ;; MOV EAX, imm32 (zero extends RAX), without a function prologue.
    (nelisp-asm-x86_64--append-bytes buf (unibyte-string #xb8 15 0 0 0))
    (nelisp-asm-x86_64-syscall buf)
    (nelisp-asm-x86_64-buffer-bytes buf)))

(provide 'nelisp-signal-compiler)
;;; nelisp-signal-compiler.el ends here
