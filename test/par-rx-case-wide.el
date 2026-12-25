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

;; The same table set in the buffer itself: `with-temp-buffer' does not
;; inherit the current table.  A negated set refuses an untranslated member
;; only where a search starts.
(dolist (pair '((?x . ?か) (?x . #xe9) (?か . ?x)))
  (let ((table (copy-case-table (standard-case-table))))
    (aset table (car pair) (car pair)) (aset table (cdr pair) (cdr pair)) (aset table (car pair) (cdr pair))
    (dotimes (i 3) (set-char-table-extra-slot table i nil))
    (dolist (s (list "xか" "かx日b" (string-to-unibyte "xb x") (unibyte-string ?x 128 ?b)))
      (with-temp-buffer
        (set-buffer-multibyte (multibyte-string-p s))
        (set-case-table table)
        (insert s)
        (dolist (fold '(nil t))
          (let ((case-fold-search fold))
            (dotimes (i 40) (string-match (format "fl-%d" i) ""))
            ;; Plain patterns in a unibyte buffer: see known-defects
            ;; (regexp-plain-unibyte-wide-case).
            (dolist (re (append (and (multibyte-string-p s) '("x" "bx" "\200"))
                                (and (multibyte-string-p s) '("x\\(\\)"))
                                '("[x]" "[^x]" "[^x]+" "[^x]*b" "[^か]" "[^x[:digit:]]"
                                  "[xb]+" "[A-Z]+" "\\cj" "\\Ca")))
              (set-match-data '(1 1))
              (prin1 (list 'own pair fold re s (string-match re s) (match-data t)
                           (progn (goto-char 1) (re-search-forward re nil t))
                           ;; Not compared: GNU indexes its 256-byte fastmap
                           ;; with a wide image (unibyte text), and refuses a
                           ;; literal whose image is Latin-1 (known-defects).
                           (if (or (and (not (multibyte-string-p s)) (eq (cdr pair) ?か))
                                   (and (eq (cdr pair) #xe9) (equal re "x")))
                               'skipped
                             (goto-char (point-max)) (re-search-backward re nil t))
                           (progn (goto-char 1) (looking-at re))))
              (terpri))))))))

;; A character of the Latin-1 range in a unibyte buffer under the standard
;; table (it used to crash).
(with-temp-buffer
  (set-buffer-multibyte nil)
  (insert (unibyte-string ?a #xe9 #xc9 ?b))
  (let ((case-fold-search t))
    (dolist (re '("é" "É" "aé"))
      (goto-char 1)
      (prin1 (list 'low re (re-search-forward re nil t)))
      (terpri))))

;; [:lower:] and [:upper:] of ASCII under a changed table.
(let ((table (copy-case-table (standard-case-table))))
  (aset table ?Q ?a) (aset table ?b ?z)
  (dotimes (i 3) (set-char-table-extra-slot table i nil))
  (with-temp-buffer
    (set-case-table table)
    (insert "bQqAzaB")
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (dotimes (i 40) (string-match (format "fl-%d" i) ""))
        (dolist (re '("[[:lower:]]" "[[:upper:]]" "[[:lower:]0]+" "[^[:upper:]]"))
          (prin1 (list 'class fold re))
          (dolist (s '("b" "Q" "q" "A" "z" "a" "B" "é" "É"))
            (prin1 (string-match re s)) (princ " "))
          (goto-char 1)
          (prin1 (re-search-forward re nil t))
          (terpri))))))
;; The same patterns again under the standard table: a program compiled
;; without folding must not outlive the table it read.
(let ((case-fold-search nil))
  (dolist (re '("[[:lower:]]" "[[:upper:]]" "[[:lower:]0]+" "[^[:upper:]]"))
    (prin1 (list 'class-std re (string-match re "bQ") (string-match re "Qb")))
    (terpri)))
