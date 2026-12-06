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

;; GNU's word-boundary test skips script and category comparisons when both
;; adjoining word characters fit in one byte, including Latin-1 characters.
(let ((case-fold-search nil))
  (dolist (subject '("aé" "漢é" "é漢"))
    (prin1 (list subject
                 (string-match "\\<é" subject)
                 (string-match "é\\>" subject)
                 (string-match-p "\\b" subject 1)
                 (string-match-p "\\B" subject 1)))
    (terpri)))

;; A category rule can separate two same-script wide characters. It cannot
;; add a boundary between two single-byte characters.
(let ((case-fold-search nil)
      (word-separating-categories '((nil . nil))))
  (dolist (subject '("aé" "漢漢"))
    (prin1 (list 'forced-separation subject
                 (string-match-p "\\b" subject 1)
                 (string-match-p "\\B" subject 1)))
    (terpri)))
;; A class-only match may reuse syntax without preparing word-boundary rules.
;; A following class-plus-assertion match must still see changed rules.
(let ((case-fold-search nil)
      (regexp "\\b[[:word:]]+")
      (text "日本漢漢 Café"))
  (with-temp-buffer
    (insert "ZZ" text "ZZ")
    (dolist (narrow '(nil t))
      (save-restriction
        (when narrow (narrow-to-region 3 (- (point-max) 2)))
        (dolist (style '(default forced default))
          (let ((word-separating-categories
                 (if (eq style 'default) word-separating-categories '((nil . nil)))))
            ;; Alternate a class-only regexp with a class and an assertion.
            (goto-char (+ (point-min) (if narrow 1 3)))
            (prin1 (list narrow style
                         (looking-at "[[:word:]]+")
                         (match-string 0)
                         (looking-at regexp)
                         (string-match regexp text 1)
                         (match-string 0 text)))
            (terpri)))))))
