;;; par-cxman4-smie-config-local.el --- local SMIE config parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (smie-setup nil #'ignore)
  (smie-config-local '((:before . 2)))
  (let ((normal (and smie-config--buffer-local t)))
    (smie-config-local nil)
    (prin1 (list normal (null smie-config--buffer-local)
                 (cxman4-capture-call #'smie-config-local)
                 (cxman4-capture-call #'smie-config-local nil t)))
    (terpri)))
