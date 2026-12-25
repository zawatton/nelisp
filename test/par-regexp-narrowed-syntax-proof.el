;;; par-regexp-narrowed-syntax-proof.el --- Narrowed syntax equivalence -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "prefix\n(foo)\nsuffix")
  (let ((case-fold-search nil)
        (parse-sexp-lookup-properties t)
        (syntax-propertize-function (lambda (_start _end) nil)))
    (put-text-property 8 9 'syntax-table '(5))
    (narrow-to-region 8 13)
    (setq-local syntax-propertize--done (point-max))
    (goto-char (point-min))
    (prin1 (list (looking-at "(\\(\\w+\\)\\_>") (match-string 1)
                 (point-min) (point-max)))
    (terpri)
    ;; A changed syntax property must be reflected in GNU-visible matching.
    (put-text-property 9 10 'syntax-table '(1))
    (goto-char (point-min))
    (prin1 (list (looking-at "(\\(\\w+\\)\\_>") (point))) (terpri)
))
