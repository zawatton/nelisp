;;; nelisp-comp.el --- Runtime bridge for GNU comp.el -*- lexical-binding: t; -*-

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

(defvar comp-deferred-pending-h (make-hash-table :test 'eq))
(defvar comp-eln-to-el-h (make-hash-table :test 'equal))
(defvar comp-installed-trampolines-h (make-hash-table))
(defvar native-comp-enable-subr-trampolines nil)
(defvar comp-loaded-comp-units-h (make-hash-table :test 'equal :weakness 'value))
(defvar comp-file-preloaded-p nil)
(defvar comp-sanitizer-active nil)
(defvar comp--\#$ "#$")

(require 'comp)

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
          (let* ((source (expand-file-name "probe.el" directory))
                 (output-directory (progn
                                     (write-region "(defun nelisp-comp--probe-leaf () 17)\n"
                                                   nil source nil 'silent)
                                     (setq output (comp-el-to-eln-filename
                                                   source (car native-comp-eln-load-path)))
                                     (file-name-directory output)))
                 (function (progn
                             (make-directory output-directory t)
                             (native-compile 'nelisp-comp--probe-leaf output))))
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

(defun nelisp-comp--record-probe ()
  (let* ((stamp (nelisp--native-probe-stamp))
         (temporary (make-temp-file (concat stamp "."))))
    (unwind-protect
        (rename-file temporary stamp t)
      (when (file-exists-p temporary) (delete-file temporary)))))

;; The NeLisp emitter can finalize in-process. Worker startup and deferred
;; load are separate stages. The default static reader cannot admit ELNs.
(when (or (native-comp-available-p)
          (and (nelisp--native-loader-p)
               (executable-find "ld")
               (condition-case nil (nelisp-comp--probe) (error nil))
               (progn
                 (condition-case nil (nelisp-comp--record-probe) (file-error nil))
                 t)))
  (advice-add 'comp--final :around #'nelisp-comp--final-in-process)
  (provide 'native-compile))

(provide 'nelisp-comp)
