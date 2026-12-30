;;; nelisp-wasm-build.el --- Build the runtime as a WebAssembly module -*- lexical-binding: t; -*-
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Doc 192 §9.  The wasm runtime is the linux-x86_64 reader program with
;; another instruction emitter (lisp/nelisp-wasm-unit.el).  This file runs
;; `nelisp-standalone--reader-units' unchanged, takes each unit's IR where
;; the native build would assemble it, and replaces the units that are
;; written in machine code.
;;
;; Usage: emacs -Q --batch -L lisp -L src -L scripts -l nelisp-wasm-build \
;;          -f nelisp-wasm-build-batch OUTPUT

;;; Code:

(require 'cl-lib)
(require 'nelisp-standalone-build)
(require 'nelisp-wasm-unit)

(defvar nelisp-wasm-build--units nil "The program's units, in link order.")
(defvar nelisp-wasm-build--defuns nil "Hash: unit name -> its IR defuns.")
(defvar nelisp-wasm-build--pending nil)

(defconst nelisp-wasm-build--replacements
  '(;; The host puts the initial stack block (argc, argv, environment,
    ;; auxiliary vector) into memory and passes its address.
    (nelisp-standalone--target-start-unit
     "start.o"
     (seq (defun _start (block) (extern-call driver block))))
    ;; The frames of `nelisp-wasm-unit' are the machine stack here, and
    ;; there are no registers to spill.
    (nelisp-standalone--gc-regs-unit
     "gc-regs.o"
     (seq (defun nl_gc_scan_regs (top)
            (extern-call nl_gc_conserv_scan (aot-current-sp) top))
          (defun nl_gc_regs_selftest (_mode) 0)))
    ;; The byte loop's prototype is x86 machine code.  Its caller reaches it
    ;; only when `nl_vmproto_mode' is set; hand the frame back unrun.
    (nelisp-standalone--vmproto-absent
     "vmproto.o"
     (seq (defun wf_vmproto_run (_code _len _mem _depth _cdata _nconst)
            (+ (shl (ptr-read-u64 (data-addr nl_vmproto_mode) 8) 17)
               (ptr-read-u64 (data-addr nl_vmproto_mode) 16)))))
    (nelisp-standalone--float-time-unit
     "float-time.o"
     (seq (defun nl_os_float_time (out)
            (let ((tv (frame-alloc 16)))
              (seq (syscall-direct 96 tv 0 0 0 0 0)
                   (nlw_write_float_time out tv))))
          (defun nlw_write_float_time (out tv)
            (seq (ptr-write-u64 out 0 3)
                 (ptr-write-u64 out 8
                                (f64-bits (f64-add (i64-to-f64 (ptr-read-u64 tv 0))
                                                   (f64-div (i64-to-f64 (ptr-read-u64 tv 8))
                                                            (bits-to-f64 4696837146684686336)))))
                 (ptr-write-u64 out 16 0) (ptr-write-u64 out 24 0) out))
          (defun nl_os_monotonic_ns ()
            (let ((ts (frame-alloc 16)))
              (seq (syscall-direct 228 1 ts 0 0 0 0)
                   (+ (* (ptr-read-u64 ts 0) 1000000000) (ptr-read-u64 ts 8)))))))
    (nelisp-standalone--source-loop-scan-unit
     "source-loop-scan.o"
     (seq (defun nl_load_source_next_paren (cursor end)
            (let ((p cursor))
              (seq (while (and (< p end) (/= (ptr-read-u8 p 0) 40))
                     (setq p (+ p 1)))
                   p)))))
    (nelisp-standalone--cons-write-unit
     "cons-write.o"
     (seq (defun wf_dirty_fx_object (cell) (extern-call wf_dirty_fx_cons cell 1))
          (defun wf_dirty_fx_cdr (cell) (extern-call wf_dirty_fx_cons cell 2)))))
  "Units in machine code: (FUNCTION-THAT-BUILDS-IT UNIT-NAME SOURCE).")

(defun nelisp-wasm-build--unit (name source)
  "Compile SOURCE as the unit NAME, bypassing the native unit cache."
  (nelisp-standalone--compile-to-unit name source))

(defun nelisp-wasm-build--call (fn)
  "Call FN with the native build's emitter and machine-code units replaced."
  (let ((advice
         `((nelisp-aot-compiler--emit-defun
            . ,(lambda (d &rest _) (push d nelisp-wasm-build--pending)))
           (nelisp-standalone--unit-from-buffer
            . ,(lambda (name _buf _arch _smap data _exported)
                 (puthash name (nreverse nelisp-wasm-build--pending)
                          nelisp-wasm-build--defuns)
                 (setq nelisp-wasm-build--pending nil)
;; Undo the qualification of data names: the linker reports
                 ;; a name that two units define.
                 (list :name name :sections (plist-get data :sections)
                       :symbols
                       (mapcar (lambda (symbol)
                                 (plist-put (copy-sequence symbol) :name
                                            (or (car (rassoc (plist-get symbol :name)
                                                             (plist-get data :references)))
                                                (plist-get symbol :name))))
                               (plist-get data :symbols)))))
           ;; These prepare or prove x86 code.
           (nelisp-aot-compiler--x86-frame-alias-definitions . ,#'ignore)
           (nelisp-aot-compiler--x86-guarded-body-facts . ,#'ignore)
           (nelisp-standalone--rooted-protocol-preflight . ,#'ignore)
           (nelisp-standalone--rooted-protocol-startup-src . ,#'ignore)
           (nelisp-standalone--reader-neln-demo-source
            . ,(lambda () '(seq (defun nl_neln_demo_exec (_ctx _x) 125))))
           (nelisp-standalone--reader-float-unit
            . ,(lambda () (nelisp-wasm-build--unit
                           "reader-float.o" nelisp-wasm-unit-operations)))
           (nelisp-standalone--vmproto-units
            . ,(lambda (units)
                 (load "nelisp-vmproto" nil t)
                 (append units (list (funcall 'nelisp-vmproto-unit 'aapcs64)))))
           ;; Neither read nor write the native cache.
           (nelisp-standalone-cachekey-entry-read . ,(lambda (&rest _) '(nil . missing)))
           (nelisp-standalone-cachekey-entry-write . ,#'ignore)
           (nelisp-standalone-cachekey-prune-p . ,#'ignore)
           ,@(mapcar (lambda (r)
                       (cons (car r) (lambda (&rest _)
                                       (nelisp-wasm-build--unit (nth 1 r) (nth 2 r)))))
                     nelisp-wasm-build--replacements))))
    (unwind-protect
        (progn
          (dolist (a advice) (advice-add (car a) :override (cdr a)))
          (funcall fn))
      (dolist (a advice) (advice-remove (car a) (cdr a))))))

(defun nelisp-wasm-build-collect ()
  "Compile the runtime's sources to IR and keep it in this Emacs."
  (unless (eq (nelisp-standalone-arena-rewrite-target) 'linux-x86_64)
    (error "The wasm runtime is built from the linux-x86_64 program"))
  (setq nelisp-wasm-build--defuns (make-hash-table :test 'equal)
        nelisp-wasm-build--pending nil)
  (let ((gc-cons-threshold (* 512 1024 1024)) (max-lisp-eval-depth 100000)
        (nelisp-standalone--native-startup-lazy t)
        (nelisp-standalone--build-version
         (nelisp-build-version nelisp-standalone--repo-root))
        (nelisp-standalone--build-source-revision
         (nelisp-build-source-revision nelisp-standalone--repo-root)))
    (nelisp-watcher-safe-reset)
    (setq nelisp-wasm-build--units
          (nelisp-wasm-build--call #'nelisp-standalone--reader-units)))
  (length nelisp-wasm-build--units))

(defconst nelisp-wasm-build--stackmap
  '(:name "stackmap.o" :sections ((bss . 1024))
    :symbols ((:name "nl_stackmap_state" :section bss :value 0)))
  "The data of the stack map unit, which holds x86 return addresses natively.
The switch word stays zero, so the collector never reads a map.")

(defun nelisp-wasm-build-link (file &optional names)
  "Link the collected program to FILE; NAMES keeps function names."
  (let ((gc-cons-threshold (* 512 1024 1024)) (max-lisp-eval-depth 100000)
        (defuns (cl-loop for unit in nelisp-wasm-build--units
                         append (gethash (plist-get unit :name)
                                         nelisp-wasm-build--defuns))))
    (prog1 (nelisp-wasm-unit-link defuns (append nelisp-wasm-build--units
                                                 (list nelisp-wasm-build--stackmap))
                                  file :entry '_start :names names)
      ;; A cold image records the digest of the program that wrote it.
      (nelisp-standalone--stamp-build-digest file))))

(defun nelisp-wasm-build-batch ()
  "Build the module named on the command line."
  (let ((file (expand-file-name (car command-line-args-left))))
    (setq command-line-args-left nil)
    (nelisp-wasm-build-collect)
    (message "%S" (nelisp-wasm-build-link file (getenv "NELISP_WASM_NAMES")))))

(provide 'nelisp-wasm-build)
;;; nelisp-wasm-build.el ends here
