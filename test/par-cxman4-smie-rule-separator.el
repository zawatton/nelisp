;;; par-cxman4-smie-rule-separator.el --- SMIE separator parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (insert "x\n")
  (goto-char (point-min))
  (let ((normal (smie-rule-separator :after)))
    (goto-char (point-max))
    (prin1 (list normal (smie-rule-separator :after)
                 (cxman4-capture-call #'smie-rule-separator)
                 (cxman4-capture-call #'smie-rule-separator :after :before)))
    (terpri)))
