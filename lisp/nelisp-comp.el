;;; nelisp-comp.el --- Runtime bridge for GNU comp.el -*- lexical-binding: t; -*-

(defun nelisp-emacs-lisp-native-compile-and-load ()
  "Compile the current buffer's file and load its native artifact."
  (interactive nil emacs-lisp-mode)
  (emacs-lisp--before-compile-buffer)
  (let* ((byte+native-compile t)
         (byte-to-native-output-buffer-file nil)
         (artifact (native-compile buffer-file-name)))
    (when artifact
      (comp--write-bytecode-file artifact)
      (load artifact nil nil t))))

(require 'emacs-parity-core-vars)
(nelisp--initialize-eln-abi)
(nelisp--initialize-native-cache-path)
(require 'emacs-cc-comp-1)
(require 'emacs-cc-comp-2)
(require 'emacs-cc-print-1)
(require 'emacs-cc-command-modes-1)
(require 'emacs-cc-census-other-w301)
(require 'emacs-cc-fns-2)
(unless (fboundp 'map-keymap) (require 'emacs-keymap-builtins))
(unless (fboundp 'command-remapping) (require 'emacs-cc-census-buffer-w201))

(defvar comp-subr-list nil
  "NeLisp primitive objects available to the front end.
The emitter independently uses the ordered imports of its GNU ABI profile.")

(defvar comp-subr-arities-h
  (let ((arities (make-hash-table :test 'equal)))
    ;; Like GNU loadup.el, snapshot the arities rather than inspecting
    ;; the current function definition each time comp.el emits a call.
    (mapatoms (lambda (name)
                (let ((function (symbol-function name)))
                  (when (subr-primitive-p function)
                    (push function comp-subr-list)
                    (puthash name (subr-arity function) arities)))))
    arities)
  "Primitive name to original arity, for the native compiler.")

(defvar comp-file-preloaded-p nil)
(defvar comp-sanitizer-active nil)
(defvar comp--\#$ "#$")

(require 'comp)

(defvar nelisp--initial-obarray)
(defvar nelisp--apropos-mapatoms-owner)
(defvar nelisp-eln-system-loader--private-copy-root)
(declare-function nelisp--intern-table-symbols nil (&rest arguments))

(define-hash-table-test 'nelisp-comp--lambda-equal #'equal #'sxhash-equal)

(defun nelisp-comp--prepare-lambda-tables (&rest _)
  "Use structural byte-function keys throughout the current GNU context."
  ;; The standalone `equal' hash-table fast path compares byte-code
  ;; functions by identity.  Relocations already use a custom comparator
  ;; with structural equality, so two byte functions can share a relocation
  ;; cell while still having separate registration fixups.  Route the two
  ;; lambda tables through Lisp `equal' from the start of LAP spilling.
  (setf (comp-ctxt-byte-func-to-func-h comp-ctxt)
        (make-hash-table :test 'nelisp-comp--lambda-equal)
        (comp-ctxt-lambda-fixups-h comp-ctxt)
        (make-hash-table :test 'nelisp-comp--lambda-equal)))

(defun nelisp-comp--probe-leaf ()
  17)

(defun nelisp-comp--probe ()
  "Verify that the GNU driver can emit, register and call a native leaf."
  (let ((original (symbol-function 'nelisp-comp--probe-leaf))
        (directory (make-temp-file "nelisp-comp-probe-" t))
        (comp-running-batch-compilation t)
        output)
    (unwind-protect
        ;; This private check precedes publishing the availability feature.
        (cl-letf (((symbol-function 'comp-ensure-native-compiler) #'ignore))
          (let* ((nelisp-eln-system-loader--private-copy-root directory)
                 (path (setq output (expand-file-name "probe.eln" directory)))
                 (function (comp--native-compile 'nelisp-comp--probe-leaf nil path)))
            (and (native-comp-function-p function)
                 (eq function (symbol-function 'nelisp-comp--probe-leaf))
                 (eql 17 (funcall function)))))
      (fset 'nelisp-comp--probe-leaf original)
      (when (and output (file-exists-p output)) (delete-file output))
      (delete-directory directory t))))

(defun nelisp-comp--final-in-process (final &rest arguments)
  "Run FINAL in-process with the NeLisp backend."
  (let ((comp-running-batch-compilation t))
    (apply final arguments)))

(defun nelisp-comp--scan-classes (scan)
  "Collect compiler classes from the initial obarray in its traversal order."
  (if (and (boundp 'nelisp--initial-obarray)
           (eq obarray nelisp--initial-obarray)
           (boundp 'nelisp--apropos-mapatoms-owner)
           (let ((walker (symbol-function 'mapatoms)))
             (or (eq walker nelisp--apropos-mapatoms-owner)
                 (and (subrp walker) (equal (subr-name walker) "mapatoms"))))
           (fboundp 'nelisp--intern-table-symbols))
      (let (classes)
        ;; The snapshot omits the two immediate symbols that mapatoms visits
        ;; first. The class lookup does not change the obarray during the scan.
        (dolist (name (cl-list* nil t (nelisp--intern-table-symbols)))
          (let ((class (cl-find-class name)))
            (when (and class (not (eq 'eieio--class (type-of class))))
              (push name classes))))
        classes)
    (funcall scan)))

(setq nelisp-comp--backend-probe-function
      (lambda ()
        (when (and (nelisp--native-loader-p)
                   (executable-find "ld")
                   (nelisp-comp--probe))
          (provide 'native-compile)
          t)))
(defalias 'nelisp-comp--initialize-backend 'native-comp-available-p)

(advice-add 'comp--spill-lap :before #'nelisp-comp--prepare-lambda-tables)
(advice-add 'comp--final :around #'nelisp-comp--final-in-process)
(when (and (fboundp 'nelisp--intern-table-symbols)
           (fboundp 'byte-compile)
           (not (byte-code-function-p (symbol-function 'nelisp-comp--scan-classes))))
  ;; Workers can load this bridge from source. Keep the per-symbol loop in
  ;; bytecode so the snapshot does not pay an evaluator call per iteration.
  (byte-compile 'nelisp-comp--scan-classes))
(advice-add 'comp--all-classes :around #'nelisp-comp--scan-classes)

(provide 'nelisp-comp)
