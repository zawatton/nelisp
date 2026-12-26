;;; par-cxman4-date-string-conversion.el --- date string parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list
        (date-to-time "1970-01-01T00:00:00Z")
        (date-to-time "2024-08-13")
        (cxman4-capture-call #'date-to-time 17)
        (parse-time-string "2024-08-13")
        (parse-time-string "2024-08-13T12:34:56+0200")
        (cxman4-capture-call #'parse-time-string 17)))
(terpri)
