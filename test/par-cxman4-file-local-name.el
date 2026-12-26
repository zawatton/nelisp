;;; par-cxman4-file-local-name.el --- local file name parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (file-local-name "/tmp/cxman4-local")
             (file-local-name "relative/path")
             (cxman4-capture-call #'file-local-name 17)))
(terpri)
