;;; par-cxman4-num-processors.el --- Processor count parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list (num-processors)
               (> (num-processors) 0)
               (cxman4-capture-call #'num-processors 1)))
  (prin1 value) (terpri))
