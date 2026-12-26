;;; par-cxman4-recursion-depth.el --- Recursion depth parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-nested-depth () (recursion-depth))
(dolist (value
         (list (recursion-depth)
               (funcall #'cxman4-nested-depth)
               (cxman4-capture-call #'recursion-depth 1)))
  (prin1 value) (terpri))
