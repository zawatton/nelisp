;;; par-cxman4-help-arglist.el --- Help function arglist parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el" (file-name-directory test-file)))
      (search-forward "(defun help-function-arglist (&rest arguments)")
      (backward-char (length "(defun help-function-arglist (&rest arguments)"))
      (eval (read (current-buffer))))))



(prin1 (list (help-function-arglist 'car)
             (help-function-arglist 'identity)))
(terpri)
(prin1 (list (help-function-arglist 'car t)
             (help-function-arglist 'cxman4-unknown-function)))
(terpri)
(prin1 (list (condition-case err (help-function-arglist)
               (error (list (car err) (cdr err))))
             (condition-case err (help-function-arglist 'car t nil)
               (error (list (car err) (cdr err))))))
(terpri)
