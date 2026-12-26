;;; par-cxman4-key-event-values.el --- Key event value parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (list (prefix-numeric-value 4) (prefix-numeric-value nil)
        (cxman4-capture-call #'prefix-numeric-value "bad"))
  (list (event-basic-type ?a) (event-basic-type '(control ?a))
        (cxman4-capture-call #'event-basic-type "a"))
  (list (event-modifiers ?a) (event-modifiers '(control ?a))
        (cxman4-capture-call #'event-modifiers "a"))))
(terpri)
