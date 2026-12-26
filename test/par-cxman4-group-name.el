;;; par-cxman4-group-name.el --- Group name lookup parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (stringp (group-name (group-gid)))
             (cxman4-capture-call #'group-name nil)
             (cxman4-capture-call #'group-name)))
(terpri)
