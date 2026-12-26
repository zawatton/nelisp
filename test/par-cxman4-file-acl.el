;;; par-cxman4-file-acl.el --- File ACL parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (file-acl default-directory)
             (file-acl "/tmp/cxman4-absent-acl")
             (cxman4-capture-call #'file-acl 17)))
(terpri)
