;;; par-cxman4-waiting-for-user-input.el --- Waiting input parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (waiting-for-user-input-p)
          (let ((unread-command-events '(?x))) (waiting-for-user-input-p))
          (cxman4-capture-call #'waiting-for-user-input-p 1)))
  (prin1 value) (terpri))
