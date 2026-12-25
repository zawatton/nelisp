;;; case tables which map ASCII to wide characters -*- lexical-binding: t; -*-
(setq print-escape-nonascii t)
(dolist (pair '((?x . ?か) (?か . ?x) (?日 . ?x) (?x . #xe9) (?b . ?α)))
  (let ((table (copy-case-table (standard-case-table))) (old (current-case-table)))
    (aset table (car pair) (car pair)) (aset table (cdr pair) (cdr pair)) (aset table (car pair) (cdr pair))
    (dotimes (i 3) (set-char-table-extra-slot table i nil))
    (unwind-protect
        (progn
          (set-case-table table)
          (dotimes (i 40) (string-match (format "fl-%d" i) ""))
          (dolist (fold '(nil t))
            (let ((case-fold-search fold))
              (dolist (re '("\\ca" "\\cj" "\\Ca" "\\Cj" "\\ca+b" "x" "か" "[xb]+" "\\(x\\)\\1" "日*x" "é" "\\_<x" "x\\_>"))
                (dolist (s (list "x" "かx日b" "日xかb é" "  xx bb" (string-to-unibyte "xb x") (unibyte-string ?x #xe9 ?\s ?b)))
                  (prin1 (list pair fold re s (string-match re s) (match-data t)
                               (with-temp-buffer
                                 (set-buffer-multibyte (multibyte-string-p s)) (insert s)
                                 (setq-local case-fold-search fold)
                                 (list (progn (goto-char 1) (re-search-forward re nil t))
                                       (progn (goto-char (point-max)) (re-search-backward re nil t))
                                       (progn (goto-char 1) (looking-at re))))))
                  (terpri))))))
      (set-case-table old))))
(let ((table (copy-case-table (standard-case-table))) (old (current-case-table)))
  (set-case-syntax-pair ?İ ?i table) (set-case-syntax-pair ?I ?ı table)
  (unwind-protect
   (progn (set-case-table table)
     (dotimes (i 40) (string-match (format "fl-%d" i) ""))
     (let ((case-fold-search t))
       (dolist (re '("i" "I" "ı" "İ" "[I]" "[ı]" "[a-z]+" "[A-Z]+" "title" "TITLE" "[[:upper:]]" "\\(I\\)\\1" "İ+"))
         (dolist (p (list re (string-to-multibyte re)))
           (dolist (s '("i" "I" "ı" "İ" "xTITLEx" "xtitlex" "xTıTLEx" "II" "Iı"))
             (prin1 (list p (multibyte-string-p p) s (string-match p s) (match-end 0))) (terpri))))))
   (set-case-table old)))

;; Sets, negated sets and literals on unibyte and multibyte subjects.
(dolist (pair '((?x . ?か) (?x . #xe9) (?か . ?x)))
  (let ((table (copy-case-table (standard-case-table))) (old (current-case-table)))
    (aset table (car pair) (car pair)) (aset table (cdr pair) (cdr pair)) (aset table (car pair) (cdr pair))
    (dotimes (i 3) (set-char-table-extra-slot table i nil))
    (unwind-protect
        (progn
          (set-case-table table)
          (let ((case-fold-search t))
            (dolist (re '("x" "[x]" "[^x]" "[か]" "[^か]" "[[:alpha:]]" "[[:upper:]x]" "[^x[:digit:]]" "\200"))
              (dolist (p (list re (string-to-multibyte re)))
                (dolist (s (list "x" "b" "かx" (string-to-unibyte "x") (string-to-multibyte "x") (unibyte-string 128)))
                  (prin1 (list pair p (multibyte-string-p p) s (multibyte-string-p s) (string-match p s) (match-data t)))
                  (terpri))))))
      (set-case-table old))))
t
