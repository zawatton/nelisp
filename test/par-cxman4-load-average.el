;;; par-cxman4-load-average.el --- Load average parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (and (listp (load-average)) (= (length (load-average)) 3))
          (and (listp (load-average t)) (= (length (load-average t)) 3))
          (cxman4-capture-call #'load-average nil nil)))
  (prin1 value) (terpri))
