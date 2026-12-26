;;; par-replace-match-case.el --- replace-match over strings: case, groups, literal -*- lexical-binding: t; -*-

(setq print-escape-newlines t text-quoting-style 'curve)

(defvar par-rmc-subjects
  '("foo bar" "Foo Bar" "FOO BAR" "fOO" "f B" "F" "f" "123" "..." "  " "a.b" "A.B" ".a" ".A"
    "été chaud" "Été Chaud" "ÉTÉ CHAUD" "straße" "日本 go" "ǅemo x" "\nab" "-Ab" "x_Y z" "1a 2B"))
(defvar par-rmc-regexps
  '("\\(.+?\\)\\( \\(.+\\)\\)?" ".+" "[^ ]+" "\\(\\w\\)\\(\\w*\\)" "[^[:alnum:]]+" "\\(z\\)?a?" ""))
(defvar par-rmc-news
  (list "" "new word" "New Word" "NEW" "x" "ß é" "\\&" "<\\&\\&>" "\\1" "\\2-\\1" "\\3" "\\9" "a\\\\b"
        "\\?" "\\" "\\x" "日本\\1語" (propertize "prop" 'p 1) (propertize "a\\&z" 'q 2)
        (unibyte-string 233 ?a) (unibyte-string 233 ?\\ ?& ?b)))

(defun par-rmc-one (subject regexp new fixedcase literal subexp)
  (let ((case-fold-search t))
    ;; A SUBEXP past the registers signals with the size of GNU's register
    ;; store, which depends on earlier searches: only groups in range here.
    (when (and (string-match regexp subject)
               (or (null subexp) (< subexp (/ (length (match-data)) 2))))
      (prin1 (list regexp subject new fixedcase literal subexp
                   (condition-case err
                       (let ((r (replace-match new fixedcase literal subject subexp)))
                         (list r (multibyte-string-p r) (match-data)))
                     (error (list (car err) (cdr err))))))
      (terpri))))

(let ((n 0))
  (dolist (subject par-rmc-subjects)
    (dolist (regexp par-rmc-regexps)
      (dolist (new par-rmc-news)
        (setq n (1+ n))
        ;; Every case/literal pair in turn, and each subexp for a few.
        (par-rmc-one subject regexp new (= (% n 4) 1) (= (% n 4) 2) nil)
        (par-rmc-one subject regexp new nil nil nil)
        (when (= (% n 7) 0)
          (dolist (subexp '(0 1 2 3))
            (par-rmc-one subject regexp new (= (% n 3) 0) (= (% n 5) 0) subexp)))))))

;; Syntax of the preceding character and of newline decides the capitalization.
(dolist (entry '((?. . "w") (?\n . "w") (?f . " ") (?- . "w")))
  (dolist (subject '(".ab cd" ".Ab" "..." "ab" "-ab" "f ab" "\n\nab"))
    (with-syntax-table (copy-syntax-table (standard-syntax-table))
      (modify-syntax-entry (car entry) (cdr entry))
      (when (string-match ".+\\(.\\|\n\\)*" subject)
        (prin1 (list entry subject (replace-match "new word" nil nil subject)))
        (terpri)))))
(dolist (case-symbols-as-words '(nil t))
  (dolist (subject '("_ab" "a_b" "A_B" "_AB"))
    (when (string-match "[a-z_]+" subject)
      (prin1 (list case-symbols-as-words subject (replace-match "new word" nil nil subject)))
      (terpri))))
;; A case table that pairs ordinary punctuation.
(let ((table (copy-sequence (standard-case-table))))
  (set-case-syntax-pair ?? ?! table)
  (with-case-table table
    (dolist (subject (quote ("??" "!!" "!A")))
      (when (string-match ".+" subject)
        (prin1 (list subject (replace-match "new word" nil nil subject)
                     (replace-match "\\&" nil nil subject)))
        (terpri)))))

;; The same SUBEXP and backslash forms replacing in a buffer.
(dolist (text '("foo bar" "Foo Bar" "FOO BAR" "été chaud"))
  (dolist (new (list "new word" "\\&" "<\\&>" "\\1-\\2" "\\\\" (propertize "p\\&" 'q 1)))
    (dolist (flags '((nil nil) (t nil) (nil t)))
      (dolist (subexp '(nil 0 1 2))
        (dolist (undo '(nil t))
          (with-temp-buffer
            (if undo (buffer-enable-undo) (setq buffer-undo-list t))
            (insert text)
            (goto-char 1)
            (when (re-search-forward "\\(\\w\\)\\(\\w*\\)" nil t)
              (prin1 (list text new flags subexp undo
                           (condition-case err
                               (progn (replace-match new (car flags) (cadr flags) nil subexp)
                                      (list (buffer-string) (point) (match-data t)))
                             (error (list (car err) (cdr err))))))
              (terpri))))))))
