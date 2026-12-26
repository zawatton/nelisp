;;; par-cxman4-text-char-description.el --- Character description parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (text-char-description ?a)
          (text-char-description ?\n)
          (text-char-description ?λ)
          (cxman4-capture-call #'text-char-description "a")))
  (prin1 value) (terpri))
