;;; par-regexp-wide-properties.el --- Wide/property lane composition -*- lexical-binding: t; -*-
(dolist (gap '(0 1 3 6 9))
  (dolist (narrow '(nil t))
    (with-temp-buffer
      (insert "!あ漢字Ää!x!")
      (goto-char (1+ gap)) (insert "_") (delete-char -1)
      (put-text-property 3 4 'syntax-table '(1))
      (put-text-property 7 8 'syntax-table '(2))
      (let ((parse-sexp-lookup-properties t) (case-fold-search nil)
            (syntax-propertize-function nil))
        (when narrow (narrow-to-region 2 9))
        (dolist (pattern '("\\w+" "\\W+" "\\sw+" "\\bあ" "字\\b" "\\_<Ää"
                           "[[:word:]]+" "[あ漢]+字" "[あ漢]+?字"))
          (goto-char (point-min))
          (let ((answer (re-search-forward pattern nil t)))
            (prin1 (list gap narrow pattern answer
                         (and answer (list (match-beginning 0) (match-end 0)))))
            (terpri)))))))
