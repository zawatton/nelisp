;;; -*- lexical-binding: t -*-
;; Where a search may start in unibyte text under a table with wide images,
;; and the ASCII case classes under changed tables.
(dolist (pair '((?x . ?か) (?x . #xe9)))
  (let ((table (copy-case-table (standard-case-table))))
    (aset table (car pair) (car pair)) (aset table (cdr pair) (cdr pair)) (aset table (car pair) (cdr pair))
    (dotimes (i 3) (set-char-table-extra-slot table i nil))
    (dolist (s '("xb x" "xxb" "bxb"))
      (with-temp-buffer
        (set-buffer-multibyte nil) (set-case-table table) (insert s)
        (let ((case-fold-search t))
          (dotimes (i 40) (string-match (format "fl-%d" i) ""))
          (dolist (re '("[^x]" "[^x]*" "[^x]*b" "[^x]*[xb]" "[^x]*[^x]" "[^x]?b" "\\([^x]\\)" "\\([^x]\\)b" "\\(?:[^x]\\)b" "\\([^x]\\)*b" "\\(?:[^x]\\|b\\)b" "[^x]\\{2\\}" "[^x][^x]" "[^x]b" "[^x]*?b" "[^x]+?b" "\\=[^x]" "\\`[^x]" "\\b[^x]" ".b" "[[:alpha:]]b" "\\wb" "\\sw" "\\(.\\)b" "x*b" "[^b]*b"))
            (prin1 (list pair s re (string-match re s) (progn (goto-char 1) (and (re-search-forward re nil t) (match-beginning 0))))) (terpri)))))))
(dolist (pr '((?İ . ?i) (?I . ?ı)))
 (let ((table (copy-case-table (standard-case-table)))) (set-case-syntax-pair (car pr) (cdr pr) table)
  (with-temp-buffer (set-case-table table) (dolist (f '(nil t)) (let ((case-fold-search f)) (dolist (re '("[[:upper:]]" "[[:lower:]]" "[^[:upper:]]" "[^[:lower:]]" "[[:upper:]a-c]" "[[:upper:]ı]+" "[[:lower:]0]+" "[[:upper:][:digit:]]")) (prin1 (list pr f re (mapcar (lambda (s) (string-match re s)) '("i" "I" "ı" "İ" "k" "K" "0" "é" "É")))) (terpri)))))))
