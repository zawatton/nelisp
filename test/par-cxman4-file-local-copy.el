;;; par-cxman4-file-local-copy.el --- local file copy parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (file-local-copy "/tmp/cxman4-local")
             (file-local-copy "relative/path")
             (cxman4-capture-call #'file-local-copy 17)))
(terpri)
