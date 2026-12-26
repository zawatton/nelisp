;;; par-cxman4-backup-file-name-p.el --- Backup name parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (backup-file-name-p "notes.txt~")
             (backup-file-name-p "notes.txt")
             (cxman4-capture-call #'backup-file-name-p 17)))
(terpri)
