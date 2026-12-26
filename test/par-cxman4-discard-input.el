;;; par-cxman4-discard-input.el --- Discard input parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (discard-input)
          (let ((unread-command-events '(?x)))
            (prog1 (discard-input) (null unread-command-events)))
          (cxman4-capture-call #'discard-input 1)))
  (prin1 value) (terpri))
