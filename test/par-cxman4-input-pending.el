;;; par-cxman4-input-pending.el --- Input pending parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (input-pending-p)
          (let ((unread-command-events '(?x))) (input-pending-p))
          (cxman4-capture-call #'input-pending-p 1)))
  (prin1 value) (terpri))
