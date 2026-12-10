;;; par-regexp-japanese-suffix.el --- Japanese category search parity -*- lexical-binding: t; -*-

(load (expand-file-name "../tools/ai/selfgate/ir-rjp-row.el"
                        (file-name-directory load-file-name)) nil t t)

(with-temp-buffer
  (selfgate-rjp-insert 12)
  (let ((step (selfgate-rjp-step)))
    (dolist (regexp selfgate-rjp-patterns)
      (let ((count (funcall step regexp))
            (data (match-data t)))
        (prin1 (list regexp count (point) (butlast data)))
        (terpri)))))

(with-temp-buffer
  (insert "外日本語、かな日本語日本語。日本語")
  (narrow-to-region 2 17)
  (goto-char (point-min))
  (let* ((regexp "\\cj+日本語")
         (bound (copy-marker 11))
         (bounded (re-search-forward regexp bound t))
         (first (butlast (match-data t))))
    (set-marker bound nil)
    (goto-char (point-min))
    (let* ((wide (re-search-forward regexp nil t))
           (greedy (butlast (match-data t)))
           (failed (re-search-forward regexp nil 'move)))
      (prin1 (list 'bounds bounded first wide greedy failed (point)
                   (butlast (match-data t))))
      (terpri))))

(with-temp-buffer
  (insert "外日本語=外日本語")
  (let ((table (copy-category-table))
        (regexp "\\c~+日本語"))
    (unless (category-docstring ?~ table)
      (define-category ?~ "Fixture category" table))
    (set-category-table table)
    (goto-char 1)
    (let ((before (re-search-forward regexp nil t)))
      (modify-category-entry ?外 ?~ table)
      (let* ((after (re-search-forward regexp nil t))
             (saved (butlast (match-data t)))
             (inhibit-changing-match-data t)
             (inhibited (re-search-forward regexp nil t)))
        (prin1 (list 'category before after saved inhibited (point)
                     (butlast (match-data t))))
        (terpri)))))

(with-temp-buffer
  (insert "かなx本語")
  (let ((table (copy-case-table (current-case-table)))
        (case-fold-search t))
    (set-case-syntax-pair ?日 ?x table)
    (set-case-table table)
    (goto-char 1)
    (let ((end (re-search-forward "\\cj+日本語" nil t)))
      (prin1 (list 'custom-fold end (and end (butlast (match-data t)))))
      (terpri))))

(let ((case-fold-search nil)
      (text "かなかなかなかなかなかなかなかなかなかなかなかな日本語終かな日本語息"))
  (dolist (regexp '("\\(\\cj+\\)日本語終"
                    "\\(\\sw+\\)日本語終"
                    "\\([^ ]+\\)日本語終"))
    (prin1 (list regexp (string-match regexp text) (match-data t)))
    (terpri)))

(with-temp-buffer
  (insert "外内" (make-string 5000 ?a))
  (let ((table (copy-category-table))
        (regexp "\\c~+"))
    (unless (category-docstring ?~ table)
      (define-category ?~ "Fixture category" table))
    (set-category-table table)
    (goto-char 1)
    (let ((before (re-search-forward regexp nil t)))
      (modify-category-entry ?外 ?~ table)
      (goto-char 1)
      (let ((after (re-search-forward regexp nil t)))
        (aset (aref table ?外) ?~ nil)
        (goto-char 1)
        (let ((live (re-search-forward regexp nil t)))
          (aset table ?内 (make-category-set "~"))
          (goto-char 1)
          (let ((changed (re-search-forward regexp nil t)))
            (prin1 (list 'category-sets before after live changed
                         (butlast (match-data t))))
            (terpri)))))))
