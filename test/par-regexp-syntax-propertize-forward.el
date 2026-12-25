;;; par-regexp-syntax-propertize-forward.el --- Forward regexp syntax properties  -*- lexical-binding: t; -*-

(dolist (lookup '(nil t))
  (with-temp-buffer
    (insert "! a @")
    (setq-local syntax-propertize-function #'ignore)
    (syntax-propertize (point-max))
    (put-text-property 1 2 'syntax-table (string-to-syntax " "))
    (setq-local parse-sexp-lookup-properties lookup)
    (let ((case-fold-search nil))
      (goto-char 1)
      (let ((hit (re-search-forward "\\(\\w+\\)" nil t)))
        (prin1 (list lookup hit (and hit (match-beginning 1))
                       (and hit (match-end 1))))
        (terpri))
      (goto-char 1)
      (condition-case failure
          (re-search-forward "\\(\\w+" nil t)
        (invalid-regexp
         (prin1 (list lookup (car failure) (point)))
         (terpri))))))
