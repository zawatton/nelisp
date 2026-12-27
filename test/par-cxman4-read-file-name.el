;;; par-cxman4-read-file-name.el --- batch file name reads -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (load (expand-file-name "cxman4-minibuffer-input-loader.el"
                          (file-name-directory test-file)) nil t))
(defun cxman4-read-file-name-capture (&rest args)
  (condition-case err (apply #'read-file-name args)
    (error (list (car err) (cdr err)))))
(let ((default-directory "/tmp/"))
  (prin1 (list (file-name-nondirectory (read-file-name "File: " "/tmp/"))
               (file-name-nondirectory (read-file-name "Empty: " "/tmp/"))
               (file-name-nondirectory (read-file-name "Default: " "/tmp/" "backup.txt"))
               (cxman4-read-file-name-capture nil))))
(terpri)
