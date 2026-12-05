;;; par-regexp-multibyte-classes.el --- Unicode search classes and boundaries -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert " Café日本　中文 link 日本link link日本 ९9 Ⅳ́ _ 🦊\n")
  (let ((case-fold-search nil))
    (dolist (regexp '("[[:space:]]+" "[^[:space:]]+" "[[:word:]]+" "[^[:word:]]+"
                      "[[:alnum:]]+" "[^[:alnum:]]+" "\\<link" "link\\>" "\\<日本" "日本\\>"))
      (goto-char (point-min))
      (let (hits)
        (while (re-search-forward regexp nil t)
          (push (list (match-beginning 0) (match-end 0)) hits))
        (prin1 (list regexp (nreverse hits)))
        (terpri)))))
