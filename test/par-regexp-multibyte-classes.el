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

;; POSIX sets read the buffer syntax table, even where position-dependent
;; syntax disagrees. Mixed programs must still check the position's properties.
(dolist (text '("aX" "日X"))
  (with-temp-buffer
    (insert "!" text "!")
    (narrow-to-region 2 (1- (point-max)))
    (let ((parse-sexp-lookup-properties t)
          (case-fold-search nil))
      (put-text-property 2 3 'syntax-table (string-to-syntax " "))
      (dolist (pattern '("[[:space:]]" "[^[:space:]]" "[[:word:]]"))
        (when (fboundp 'nlre--nat-anchored-program)
          (let ((entry (nlre--nat-anchored-program pattern nil)))
            (unless (and entry (nlre--nat-entry-ready entry))
              (error "Pure character set declined: %s" pattern))))
        (goto-char (point-min))
        (let ((at (looking-at pattern))
              (found (re-search-forward pattern (point-max) t)))
          (prin1 (list text pattern at found
                       (and found (list (match-beginning 0) (match-end 0)))))
          (terpri)))
      (dolist (pattern '("[[:word:]]\\s-" "\\<[[:word:]]"))
        (when (fboundp 'nlre--nat-anchored-program)
          (let ((entry (nlre--nat-anchored-program pattern nil)))
            (unless (and entry (not (nlre--nat-entry-ready entry)))
              (error "Positional syntax guard was skipped: %s" pattern))))
        (prin1 (list text pattern 'position-dependent))
        (terpri)))))
