;;; par-regexp-anchor-starters.el --- Per-alternative search candidates -*- lexical-binding: t; -*-

(load (expand-file-name "../tools/ai/selfgate/ir-rxos-row.el"
                        (file-name-directory load-file-name)) nil t t)

;; Empty branches, nullable prefixes and unsupported consuming starts must
;; decline any proof that would skip a possible match, including at the end.
(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (regexp (list "^foo\\|bar" "\\(?:^foo\\|^bar\\)"
                          "\\(?:^foo\\|sand\\|kilo\\)" "^foo\\|"
                          "^foo\\|[ \t]*bar" "^foo\\|日本"
                          "^foo\\|\\=bar" "\\`foo\\|bar"
                          "^foo\\|\\_<bar\\_>" "^foo\\|[a-z]+!"
                          selfgate-rxos-regexp "^\\*+ "))
      (dolist (text (list "日本語 BAR bar\nfoo\nbar" "FOO\nfoo\n日本"
                          "日本 ſand Kilo sand kilo" "\n\n" ""
                          "日本\\end{itemize}" "  #+END_SRC" "** Heading"))
        (dolist (start '(0 1 4))
          (when (<= start (length text))
            (set-match-data '(0 0))
            (let ((hit (string-match regexp text start)))
              (prin1 (list fold regexp text start hit (match-data t)))
              (terpri))))))))

(with-temp-buffer
  (insert "日本 no match\n** Heading\nbody BAR bar\nfoo\n")
  (dolist (fold '(nil t))
    (let ((case-fold-search fold))
      (dolist (regexp (list selfgate-rxos-regexp "^\\*+ " "^foo\\|bar" "^foo\\|\\=body"))
        (dolist (origin '(1 2 5 13 24 30))
          (dolist (bound (list origin (min (point-max) (+ origin 4)) (point-max)))
            (goto-char origin)
            (set-match-data '(1 1))
            (let ((hit (re-search-forward regexp bound t)))
              (prin1 (list 'buffer fold regexp origin bound hit (point) (match-data t)))
              (terpri)))))))
  ;; A changed syntax table and a nonstandard case canon must use the live
  ;; matcher. Installing a standard-derived table still makes it mutable.
  (let ((table (copy-syntax-table)))
    (modify-syntax-entry ?b "." table)
    (set-syntax-table table)
    (goto-char 1)
    (prin1 (list 'syntax (re-search-forward "^foo\\|\\_<bar\\_>" nil t)))
    (terpri))
  (let ((case-fold-search t) (table (copy-case-table (standard-case-table))))
    (set-case-syntax-pair ?b ?Z table)
    (set-case-table table)
    (goto-char 1)
    (let ((hit (re-search-forward "^foo\\|Zar" nil t)))
      (prin1 (list 'custom-case hit (match-data t)))
      (terpri))))

;; Point assertions cannot use a snapshot's starter proof. Exercise both
;; branch orders, nested alternatives, bounds, narrowing and live syntax.
;; Keep non-ASCII text so the multibyte candidate path is eligible.
(with-temp-buffer
  (insert "日本 foo\nbody tail\nfoo\n")
  (dolist (fold '(nil t))
    (let ((case-fold-search fold))
      (dolist (narrow '(nil t))
        (save-restriction
          (when narrow (narrow-to-region 4 (1- (point-max))))
          (dolist (other '("^foo" "tail$" "\\`foo" "foo\\'" "\\bbody\\b"))
            (dolist (regexp (list (concat other "\\|\\=body")
                                  (concat "\\=body\\|" other)
                                  (concat "\\(?:" other "\\|\\=body\\)")))
              (dolist (origin (list (point-min) 8 9 (point-max)))
                (dolist (bound (list origin (min (point-max) (+ origin 4)) (point-max)))
                  (goto-char origin)
                  (set-match-data '(1 1))
                  (let ((hit (re-search-forward regexp bound t)))
                    (prin1 (list 'point-alternative fold narrow regexp origin bound
                                 hit (point) (match-data t)))
                    (terpri)))))))))))
