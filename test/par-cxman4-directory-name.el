;;; par-cxman4-directory-name.el --- Directory name predicate parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-fileio-1.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun directory-name-p (&rest arguments)")
      (backward-char (length "(defun directory-name-p (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(prin1 (list (directory-name-p "a/b/")
             (directory-name-p "a/b")
             (directory-name-p "")
             (directory-name-p "λ/")))
(terpri)
(prin1 (list (condition-case err (directory-name-p)
               (error (list (car err) (cdr err))))
             (condition-case err (directory-name-p "x" nil)
               (error (list (car err) (cdr err))))))
(terpri)
