;;; par-cxman4-current-time-string.el --- fixed current time strings -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list
        (current-time-string (encode-time 0 0 0 1 1 1970 t) "UTC")
        (current-time-string (encode-time 59 59 23 31 12 1969 t) "UTC")
        (cxman4-capture-call #'current-time-string "bad" "UTC")))
(terpri)
