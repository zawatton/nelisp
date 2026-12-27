;;; par-cxman4-directory-name-p.el --- Directory name predicate parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-fileio-1.el"
                                              (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(unless (fboundp 'directory-name-p)")
      (backward-char (length "(unless (fboundp 'directory-name-p)"))
      (eval (read (current-buffer))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (directory-name-p "/tmp/")
             (directory-name-p "file")
             (directory-name-p "")
             (cxman4-capture-call #'directory-name-p 17)
             (cxman4-capture-call #'directory-name-p)))
(terpri)
