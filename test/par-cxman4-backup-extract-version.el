;;; par-cxman4-backup-extract-version.el --- Backup version extraction parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defvar backup-extract-version-start 6)
(let ((backup-extract-version-start 6))
  (prin1 (list (backup-extract-version "file.~3~")
               (backup-extract-version "file.~x~")
               (cxman4-capture-call #'backup-extract-version 17))))
(terpri)
