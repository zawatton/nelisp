;;; par-regexp-word-property.el --- syntax property word boundary parity -*- lexical-binding: t; -*-
(let ((case-fold-search nil) (parse-sexp-lookup-properties t) (subject (copy-sequence "\"alpha\" alpha-beta")) (syntax (string-to-syntax ".")))
  (string-match "\\_<alpha\\_>" "alpha")
  (put-text-property 0 1 'syntax-table syntax subject)
  (let ((position (string-match "\\_<alpha\\_>" subject)))
    (prin1 (list position (match-data t)))
    (terpri)))
