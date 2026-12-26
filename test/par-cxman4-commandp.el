;;; par-cxman4-commandp.el --- Command predicate parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (commandp 'forward-char)
             (commandp nil)
             (cxman4-capture-call #'commandp 17)))
(terpri)
