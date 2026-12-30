;;; nelisp-test-lowered-source.el --- Read unit sources as primitives -*- lexical-binding: t; -*-

;;; Commentary:
;; Native unit sources spell the WORD layout with the `vw-' forms of
;; nelisp-value-layout.el.  A test that reads a source constant and judges or
;; runs it with its own stubs requires this file before loading the units:
;; every constant a later load defines is lowered to the primitive forms the
;; compiler gets.

;;; Code:

(require 'nelisp-value-layout)

(defun nelisp-test-lowered-source--file (file)
  "Lower the variables that loading FILE defined."
  (dolist (item (cdr (assoc file load-history)))
    (when (and (symbolp item) (boundp item) (consp (symbol-value item))
               (string-prefix-p "nelisp-" (symbol-name item)))
      (set item (nelisp-value-layout-lower (symbol-value item))))))

;; Generators return the forms from functions too.
(defun nelisp-test-lowered-source--functions (file)
  "Lower what the `-defuns' and `-helpers' generators of FILE return."
  (dolist (item (cdr (assoc file load-history)))
    (when (and (eq (car-safe item) 'defun) (symbolp (cdr item))
               (string-match-p "\\`nelisp-.*-\\(?:defuns\\|helpers\\)\\'"
                               (symbol-name (cdr item))))
      (advice-add (cdr item) :filter-return #'nelisp-value-layout-lower))))

(add-hook 'after-load-functions #'nelisp-test-lowered-source--file)
(add-hook 'after-load-functions #'nelisp-test-lowered-source--functions)

;; Passes that return code emit the forms too; the compiler lowers them later.
(dolist (function '(nelisp-cc-env-lookup-function--legacy-form
                    nelisp-cc-fxir-native--lower nelisp-cc-fxir-native--defun
                    nelisp-cc-fxir-native-source))
  (advice-add function :filter-return #'nelisp-value-layout-lower))

(provide 'nelisp-test-lowered-source)
;;; nelisp-test-lowered-source.el ends here
