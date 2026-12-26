;;; par-cxman4-make-backup-file-name.el --- Backup name parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (string-suffix-p "~" (make-backup-file-name "cxman4-file"))
          (stringp (make-backup-file-name ""))
          (cxman4-capture-call #'make-backup-file-name 42)))
  (prin1 value) (terpri))
