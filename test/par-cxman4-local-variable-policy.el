;;; par-cxman4-local-variable-policy.el --- Local variable policy -*- lexical-binding: t; -*-

(defvar cxman4-policy-value 9)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (list (make-variable-buffer-local 'cxman4-policy-value)
        (make-variable-buffer-local 'cxman4-policy-value)
        (cxman4-capture-call #'make-variable-buffer-local 17))
  (list (local-variable-if-set-p 'cxman4-policy-value)
        (with-temp-buffer
          (make-local-variable 'cxman4-policy-value)
          (local-variable-if-set-p 'cxman4-policy-value (current-buffer)))
        (cxman4-capture-call #'local-variable-if-set-p 17))))
(terpri)
