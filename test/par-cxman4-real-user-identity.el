;;; par-cxman4-real-user-identity.el --- Real user identity shape parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (stringp (user-real-login-name))
          (and (stringp (user-real-login-name))
               (not (string-empty-p (user-real-login-name))))
          (cxman4-capture-call #'user-real-login-name 1)
          (integerp (user-real-uid))
          (and (integerp (user-real-uid)) (>= (user-real-uid) 0))
          (cxman4-capture-call #'user-real-uid 1)))
  (prin1 value) (terpri))
