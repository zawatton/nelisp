;;; par-cxman4-smie-down-list.el --- SMIE down-list parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (insert "(a (b))")
  (smie-setup nil nil)
  (goto-char (point-min))
  (let ((normal (progn (smie-down-list 1) (point))))
    (goto-char (point-max))
    (prin1 (list normal
                 (progn (smie-down-list -1) (point))
                 (cxman4-capture-call #'smie-down-list nil)
                 (cxman4-capture-call #'smie-down-list 1 2)))
    (terpri)))
