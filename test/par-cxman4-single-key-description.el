;;; par-cxman4-single-key-description.el --- Single key description parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (single-key-description ?a)
          (single-key-description ?λ)
          (cxman4-capture-call #'single-key-description "a")))
  (prin1 value) (terpri))
