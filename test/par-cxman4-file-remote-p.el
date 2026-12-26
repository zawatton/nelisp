;;; par-cxman4-file-remote-p.el --- remote path predicate parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-file-remote-handler (operation file &optional identification connected)
  (ignore operation file connected)
  (pcase identification
    ('method "ssh")
    ('user "cxman4")
    ('host "example.invalid")
    ('localname "/tmp/remote")
    (_ "/ssh:cxman4@example.invalid:")))
(let ((file-name-handler-alist
       (cons '("\\`/ssh:" . cxman4-file-remote-handler)
             file-name-handler-alist)))
  (prin1 (list
          (file-remote-p "/tmp/cxman4-local")
          (file-remote-p "/ssh:cxman4@example.invalid:/tmp/remote" 'method)
          (file-remote-p "/ssh:cxman4@example.invalid:/tmp/remote" 'user)
          (file-remote-p "/ssh:cxman4@example.invalid:/tmp/remote" 'host)
          (file-remote-p "/ssh:cxman4@example.invalid:/tmp/remote" 'localname)
          (file-remote-p "/ssh:cxman4@example.invalid:/tmp/remote" 'method t)
          (cxman4-capture-call #'file-remote-p 17)))
  (terpri))
