;;; par-cxman4-event-click-count.el --- Event click count parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (event-click-count 'mouse-1)
          (event-click-count 'double-mouse-1)
          (cxman4-capture-call #'event-click-count)))
  (prin1 value) (terpri))
