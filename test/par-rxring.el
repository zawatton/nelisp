;;; par-rxring.el --- Native string-match entry rings -*- lexical-binding: t; -*-

(defun par-rxring-row (label &rest values)
  (prin1 (cons label values))
  (terpri))

(defun par-rxring-run (regexps subjects)
  "Return all results of REGEXPS against SUBJECTS."
  (let (out)
    (dolist (re regexps)
      (dolist (s subjects)
        (push (if (string-match re s) (match-data t) nil) out)
        (push (string-match-p re s) out)))
    (nreverse out)))

(defun par-rxring-sum (value)
  "Short digest of VALUE."
  (md5 (prin1-to-string value)))

;; 100 regexps in rotation, repeated so that rows are stored and reused.
(let ((regexps (let (l)
                 (dotimes (i 100)
                   (push (pcase (% i 5)
                           (0 (format "a%d\\'" i))
                           (1 (format "\\`x%d" i))
                           (2 (format "[[:alnum:]]+%d" (% i 10)))
                           (3 (format "\\(q\\)\\(%d\\)" (% i 10)))
                           (_ (format "\\`[[:alpha:]]%d*" i)))
                         l))
                 (nreverse l)))
      (subjects '("x1 a0 q3 z7" "A5" "q9" "" "é q5 a10\n")))
  (dolist (fold '(t nil))
    (let ((case-fold-search fold) (sums nil))
      (dotimes (_ 4)
        (push (par-rxring-sum (par-rxring-run regexps subjects)) sums))
      (par-rxring-row 'rotation fold sums))))

;; A regexp changed in place between calls.
(let ((re (copy-sequence "\\`abc")) out)
  (dotimes (_ 4) (push (string-match-p re "abc") out))
  (aset re 4 ?x)
  (dotimes (_ 4) (push (string-match-p re "abc") out))
  (dotimes (_ 4) (push (string-match re "abx") out))
  (aset re 4 ?c)
  (dotimes (_ 4) (push (string-match re "abc") out))
  (par-rxring-row 'aset (nreverse out)))

;; The same with a class regexp answered by the quick path first.
(let ((re (copy-sequence "\\`[[:alpha:]]")) out)
  (dotimes (_ 4) (push (string-match-p re "abc") out))
  (dotimes (_ 4) (push (string-match-p re "1bc") out))
  (aset re 4 ?d)
  (aset re 5 ?i)
  (par-rxring-row 'aset-class (nreverse out)
                  (condition-case nil (string-match-p re "1") (error 'err))))

;; Equal but not eq regexps.
(let (out)
  (dotimes (i 8)
    (push (string-match (copy-sequence "b+c\\'") (if (% i 2) "abbbc" "a")) out)
    (push (match-data t) out))
  (par-rxring-row 'copies (nreverse out)))

;; Case folding switched between calls.
(let ((re "abc\\|[d-f]+") out)
  (dotimes (i 12)
    (let ((case-fold-search (= 0 (% i 3))))
      (push (string-match re "xxABCDE") out)
      (push (string-match-p re "ABC") out)))
  (par-rxring-row 'fold (nreverse out)))

;; Case table changes.
(let ((table (copy-case-table (standard-case-table))) out)
  (dotimes (_ 4) (push (string-match "a+\\'" "xAA") out))
  (with-temp-buffer
    (set-case-table table)
    (dotimes (_ 3) (push (string-match "a+\\'" "xAA") out))
    (set-case-syntax-pair ?Q ?a table)
    (set-case-table table)
    (dotimes (_ 3) (push (string-match "a+\\'" "xQQ") out)))
  (dotimes (_ 3) (push (string-match "a+\\'" "xQQ") out))
  (par-rxring-row 'case-table (nreverse out)))

;; Syntax table changes.
(with-temp-buffer
  (set-syntax-table (make-syntax-table))
  (let (out)
    (dolist (re '("\\`\\w+" "\\_<a\\sw*" "\\`[[:alnum:]]+" "[[:word:]]+\\'"
                  "\\`[[:space:]]+" "\\s_+"))
      (dotimes (_ 3) (push (string-match re "a_b c") out) (push (match-data t) out))
      (modify-syntax-entry ?_ "w")
      (dotimes (_ 3) (push (string-match re "a_b c") out) (push (match-data t) out))
      (modify-syntax-entry ?_ "_"))
    (par-rxring-row 'syntax (nreverse out))))

;; Garbage collection between calls.
(let (out)
  (dotimes (i 6)
    (dotimes (j 20)
      (let ((re (format "g%d+z" j)))
        (push (string-match re "g1g19zz") out)))
    (when (= 0 (% i 2)) (garbage-collect))
    (push (string-match "\\`[[:alnum:]]" "abc") out)
    (push (string-match-p "\\`[[:alnum:]]" "-") out))
  (par-rxring-row 'gc (par-rxring-sum out) (length out)))

;; Regexps answered by the quick paths, with every match data setting.
(let (out)
  (dolist (re '("\\`[[:alnum:]]" "\\`[[:alpha:]]" "[[:digit:]]" "foo"
                "\\`[[:upper:]]" "\\`[[:multibyte:]]"))
    (dolist (s '("abc" "1foo" "" "-" "éx" "Ab"))
      (dolist (fold '(t nil))
        (let ((case-fold-search fold))
          (string-match "zz\\(z\\)" "zzz")
          (dotimes (_ 3)
            (push (list (string-match-p re s) (match-data t)
                        (string-match re s) (match-data t))
                  out))
          (let ((inhibit-changing-match-data t))
            (string-match "zz" "azz")
            (push (list (string-match re s) (match-data t)) out))))))
  (par-rxring-row 'quick (par-rxring-sum out) (length out)))

;; search-spaces-regexp.
(let (out)
  (dotimes (i 8)
    (let ((search-spaces-regexp (and (= 0 (% i 2)) "[ \t]+")))
      (push (string-match "a b" "a   b a b") out)
      (push (string-match-p "\\`[[:alnum:]] x" "a  x") out)))
  (par-rxring-row 'spaces (nreverse out)))

;; Buffer searches over more regexps than one set holds.
(with-temp-buffer
  (dotimes (i 40) (insert (format "k%d v%d\n" i i)))
  (let (out)
    (dotimes (_ 3)
      (dotimes (i 30)
        (goto-char (point-min))
        (push (re-search-forward (format "^k%d \\(v[0-9]+\\)$" i) nil t) out)
        (push (match-string 1) out)))
    (par-rxring-row 'buffer (par-rxring-sum out) (length out))))
