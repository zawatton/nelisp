;;; par-cxman4-lock-names.el --- Lock file name parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (make-lock-file-name "/tmp/cxman4-file")
             (make-lock-file-name "/tmp/cxman4-dir/file")
             (cxman4-capture-call #'make-lock-file-name 17)))
(terpri)
