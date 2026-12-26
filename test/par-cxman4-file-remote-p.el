;;; par-cxman4-file-remote-p.el --- remote path predicate parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list
        (file-remote-p "/tmp/cxman4-local")
        (file-remote-p "/ssh:cxman4@example.invalid:/tmp/remote" 'method)
        (cxman4-capture-call #'file-remote-p 17)))
(terpri)
