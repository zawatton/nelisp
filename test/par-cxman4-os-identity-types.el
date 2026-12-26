;;; par-cxman4-os-identity-types.el --- OS identity shape parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (stringp (system-name))
          (and (stringp (system-name)) (not (string-empty-p (system-name))))
          (cxman4-capture-call #'system-name 1)
          (integerp (user-uid))
          (and (integerp (user-uid)) (>= (user-uid) 0))
          (cxman4-capture-call #'user-uid 1)
          (integerp (group-gid))
          (and (integerp (group-gid)) (>= (group-gid) 0))
          (cxman4-capture-call #'group-gid 1)))
  (prin1 value) (terpri))
