;;; par-mode-entry.el --- Batch major-mode setup parity -*- lexical-binding: t; -*-

(dolist (mode '(emacs-lisp-mode lisp-data-mode text-mode))
  (with-temp-buffer
    (funcall mode)
    (prin1 (list 'edit-hooks mode
                 (local-variable-p 'before-change-functions)
                 before-change-functions
                 (local-variable-p 'after-change-functions)
                 after-change-functions))
    (terpri)))

(let* ((events nil)
       (record (lambda (event) (push (list event major-mode comment-start) events)))
       (change-major-mode-hook (list (lambda () (funcall record 'before-mode))))
       (change-major-mode-after-body-hook
        (list (lambda () (funcall record 'after-body))))
       (prog-mode-hook (list (lambda () (funcall record 'prog-mode))))
       (lisp-data-mode-hook (list (lambda () (funcall record 'lisp-data-mode))))
       (emacs-lisp-mode-hook (list (lambda () (funcall record 'emacs-lisp-mode))))
       (after-change-major-mode-hook
        (append after-change-major-mode-hook
                (list (lambda () (funcall record 'after-mode))))))
  (with-temp-buffer
    (setq-local comment-start "old")
    (emacs-lisp-mode)
    (prin1 (list 'mode-hooks (nreverse events)))
    (terpri)
    (prin1 (list 'mode-locals
                 major-mode
                 (eq (syntax-table) emacs-lisp-mode-syntax-table)
                 (eq local-abbrev-table emacs-lisp-mode-abbrev-table)
                 (eq (current-local-map) emacs-lisp-mode-map)
                 (local-variable-p 'font-lock-defaults)
                 (car font-lock-defaults)
                 parse-sexp-lookup-properties
                 syntax-propertize-function))
    (terpri)))

(with-temp-buffer
  (emacs-lisp-mode)
  (let (events)
    (add-hook 'before-change-functions
              (lambda (beg end) (push (list 'before beg end) events)) nil t)
    (add-hook 'after-change-functions
              (lambda (beg end old) (push (list 'after beg end old) events)) nil t)
    (insert "ab")
    (delete-region 1 2)
    (prin1 (list 'user-edit-hooks (nreverse events) (buffer-string)))
    (terpri)))

(with-temp-buffer
  (insert (make-string 6000 ?x) "\n(total 123)\n")
  (goto-char (point-min))
  (let* ((case-fold-search nil)
         (found (re-search-forward "(total \\([[:digit:]]+\\))" (point-max) t))
         (miss (re-search-forward "missing" (point-max) t)))
    (prin1 (list 'full-buffer-search found miss (point)
                 (match-beginning 0) (match-string 1)))
    (terpri)))
