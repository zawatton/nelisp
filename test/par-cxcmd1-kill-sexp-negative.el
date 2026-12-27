;; -*- lexical-binding: t; -*-
(defun par-cxcmd1--reload-form (relative marker symbol)
  (let ((file (expand-file-name relative (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward marker nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (unless form (error "Definition not found: %s" symbol))
    (when (fboundp symbol) (fmakunbound symbol))
    (eval form t)))
(when (fboundp 'nelisp-ec-buffer-p)
  (par-cxcmd1--reload-form "../packages/emacs-lib-core/src/emacs-stub.el"
                           "(defmacro save-match-data" 'save-match-data)
  (par-cxcmd1--reload-form "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                           "(defun kill-sexp" 'kill-sexp))
(with-temp-buffer
  (insert "(a b) c")
  (emacs-lisp-mode)
  (goto-char 6)
  (set-match-data nil)
  (kill-sexp -1)
  (princ (format "TEXT %S\nPOINT %S\nMARK %S\nKILL %S\nMATCH %S\n"
                 (buffer-string) (point) (mark t) (car kill-ring) (match-data t))))
