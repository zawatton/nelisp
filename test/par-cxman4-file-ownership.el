;;; par-cxman4-file-ownership.el --- File ownership queries parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (list (integerp (file-user-uid))
        (let ((default-directory "/__cxman4_missing_path__/"))
          (integerp (file-user-uid)))
        (cxman4-capture-call #'file-user-uid 'extra))
  (list (integerp (file-group-gid))
        (let ((default-directory "/__cxman4_missing_path__/"))
          (integerp (file-group-gid)))
        (cxman4-capture-call #'file-group-gid 'extra))))
(terpri)
