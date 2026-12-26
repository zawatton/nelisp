;;; par-cxman4-kill-local-variables.el --- Local reset parity -*- lexical-binding: t; -*-

(defvar cxman4-reset-value 4)
(put 'cxman4-reset-value 'permanent-local t)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (with-temp-buffer
    (make-local-variable 'cxman4-reset-value)
    (setq cxman4-reset-value 9)
    (kill-all-local-variables)
    (list major-mode cxman4-reset-value (local-variable-p 'cxman4-reset-value)))
  (with-temp-buffer
    (make-local-variable 'cxman4-reset-value)
    (setq cxman4-reset-value 11)
    (kill-all-local-variables)
    (list major-mode cxman4-reset-value (local-variable-p 'cxman4-reset-value)))
  (cxman4-capture-call #'kill-all-local-variables nil nil)))
(terpri)
