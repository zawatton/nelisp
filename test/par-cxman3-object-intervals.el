;; -*- lexical-binding: t; -*-
(defun cxman3-interval-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (cdr err)))))
(prin1 (list (object-intervals (propertize "foo" 'face 'bold))
             (object-intervals (propertize "foo" 'face 'bold 'help-echo "tip"))
             (cxman3-interval-capture (lambda () (object-intervals 7)))
             (cxman3-interval-capture (lambda () (object-intervals)))))
(terpri)
