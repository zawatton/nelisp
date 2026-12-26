;;; par-cxman4-user-full-name.el --- Full user name lookup parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (stringp (user-full-name))
             (null (user-full-name "cxman4-no-such-user"))
             (cxman4-capture-call #'user-full-name nil nil)))
(terpri)
