;;; par-cxman4-current-active-maps.el --- Active keymap parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (and (current-active-maps) t)
          (and (current-active-maps nil 1) t)
          (cxman4-capture-call #'current-active-maps nil 1 nil)))
  (prin1 value) (terpri))
