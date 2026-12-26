;;; par-cxman4-current-clock-shapes.el --- Current clock shape parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (and (listp (current-time)) (= (length (current-time)) 4))
          (time-less-p nil (current-time))
          (cxman4-capture-call #'current-time 1)
          (consp (current-cpu-time))
          (and (consp (current-cpu-time)) (integerp (car (current-cpu-time))))
          (cxman4-capture-call #'current-cpu-time 1)))
  (prin1 value) (terpri))
