;;; par-looking-at.el --- looking-at parity -*- lexical-binding: t; -*-
;; Every row prints the value of its body and the match data afterwards.
(setq print-escape-newlines t)
(setq text-quoting-style (quote curve))
(defun par-la-row (label text body)
  (with-temp-buffer
    (insert text)
    (goto-char 1)
    (set-match-data nil)
    (let* ((result (condition-case err (funcall body) (error (cons 'ERROR err))))
           (md (match-data t)))
      (princ (format "%s %S %S\n" label result
                     (mapcar (lambda (x) (if (bufferp x) 'buf x)) md))))))
(defun par-la-each (prefix text setup res)
  (dolist (re res)
    (par-la-row (format "%s %S" prefix re) text
                (lambda () (funcall setup) (looking-at re)))))
(defconst par-la-anchors
  '("^cd" "\\`cd" "cd$" "cd\\'" "$" "\\'" "^$" "\\`\\'" "^" "\\`" "\\=cd" "\\(c\\)\\(x\\)?d"
    "\\bcd" "\\<cd\\>" "[[:space:]]*" "[[:alnum:]]+" "" "c\\(d\\)\\'"))
(par-la-each "narrow-begv" "ab\ncdEF\ngh" (lambda () (narrow-to-region 4 6) (goto-char 4)) par-la-anchors)
(par-la-each "narrow-midline" "abcdefgh" (lambda () (narrow-to-region 3 5) (goto-char 3)) par-la-anchors)
(par-la-each "narrow-zv" "abcdefgh" (lambda () (narrow-to-region 3 5) (goto-char 5)) par-la-anchors)
(par-la-each "narrow-zv-line" "ab\ncd\ngh" (lambda () (narrow-to-region 4 6) (goto-char 6)) par-la-anchors)
(par-la-each "narrow-gap" "abcdefgh" (lambda () (goto-char 5) (insert "X") (delete-char -1)
                                      (narrow-to-region 3 7) (goto-char 3))
             '("^cdef\\'" "\\`cdef$" "cd\\(ef\\)"))
(par-la-each "narrow-multibyte" "あいうえおかき" (lambda () (goto-char 4) (insert "X") (delete-char -1)
                                               (narrow-to-region 3 6) (goto-char 3))
             '("^うえ" "\\`う\\(え\\)お\\'" "うえお$" "...\\'" "[[:alnum:]]+$"))
(par-la-each "plain-bob" "cd\nx" (lambda ()) par-la-anchors)
(par-la-each "plain-eob" "cd" (lambda () (goto-char (point-max))) par-la-anchors)
(dolist (fold '(nil t))
  (par-la-row (format "fold %S" fold) "FooBar"
              (lambda () (let ((case-fold-search fold))
                           (list (looking-at "foo") (looking-at "[a-z]+") (looking-at "[[:upper:]]+") (looking-at "Foo\\(bar\\)?")))))
  (par-la-row (format "fold-local %S" fold) "FooBar"
              (lambda () (setq-local case-fold-search fold) (looking-at "foobar"))))
(par-la-row "syntax-modify" "ab_cd x"
            (lambda () (let ((table (make-syntax-table)))
                         (set-syntax-table table)
                         (let ((a (progn (looking-at "[[:word:]]+") (match-end 0)))
                               (s (progn (looking-at "[[:space:]]*") (match-end 0))))
                           (modify-syntax-entry ?_ "w" table)
                           (modify-syntax-entry ?a " " table)
                           (list a s (progn (looking-at "[[:word:]]+") (and (match-beginning 0) (match-end 0)))
                                 (progn (looking-at "[[:space:]]*") (match-end 0)))))))
(par-la-row "syntax-switch" "ab_cd x"
            (lambda () (let ((one (make-syntax-table)) (two (make-syntax-table)) (out nil))
                         (modify-syntax-entry ?_ "w" two)
                         (dolist (table (list one two one two) (nreverse out))
                           (set-syntax-table table)
                           (looking-at "[[:word:]]+")
                           (push (match-end 0) out)))))
(par-la-row "syntax-property" "a-b c"
            (lambda () (put-text-property 2 3 'syntax-table (string-to-syntax "w"))
              (list (let ((parse-sexp-lookup-properties t)) (looking-at "\\sw+") (match-end 0))
                    (let ((parse-sexp-lookup-properties nil)) (looking-at "\\sw+") (match-end 0)))))
(par-la-row "inhibit-modify" "abc" (lambda () (set-match-data '(2 3)) (list (looking-at "ab" t) (match-data t))))
(par-la-row "inhibit-var" "abc" (lambda () (set-match-data '(2 3)) (let ((inhibit-changing-match-data t)) (list (looking-at "ab") (match-data t)))))
(par-la-row "looking-at-p" "abc" (lambda () (set-match-data '(2 3)) (list (looking-at-p "a\\(b\\)") (match-data t))))
(par-la-row "miss-keeps" "abc" (lambda () (set-match-data '(2 3)) (list (looking-at "x") (match-data t))))
(par-la-row "unmatched-groups" "abc" (lambda () (list (looking-at "a\\(x\\)?b\\(c\\)\\(y\\)?") (match-data t))))
(par-la-row "unibyte" "abc" (lambda () (set-buffer-multibyte nil) (goto-char 1) (looking-at "a\\(b\\)c")))
(par-la-row "invalid" "abc" (lambda () (looking-at "\\(a")))
(par-la-row "after-invalid" "abc" (lambda () (condition-case nil (looking-at "\\(") (error nil)) (looking-at "ab")))
(par-la-row "spaces-regexp" "a   b" (lambda () (let ((search-spaces-regexp " +")) (list (looking-at "a b") (match-data t)))))
(par-la-row "string-changed" "abc" (lambda () (let ((re (copy-sequence "abd"))) (list (looking-at re) (progn (aset re 2 ?c) (looking-at re))))))
;; The rows below call `looking-at' several times with equal regexps, so the
;; later calls take the memoized route.
(defun par-la-thrice (re)
  (let (out)
    (dotimes (_ 3 (nreverse out))
      (set-match-data '(1 2))
      (push (list (looking-at re)
                  (mapcar (lambda (x) (if (bufferp x) 'buf x)) (match-data t)))
            out))))
(dolist (re '("ab" "a\\(b\\)\\(x\\)?" "x" "a\\(x\\)*b\\(c\\)" "[a-z]+" "a.c$" "^ab" "\\`ab"
              "abc\\'" "" "\\(?:ab\\)\\{1,2\\}" "[^x]*" "\\(a\\)\\1?"))
  (par-la-row (format "thrice %S" re) "abc\nabd" (lambda () (par-la-thrice re))))
(dolist (re '("^cd\\(e\\)" "f$" "\\`" "e" "d\\(x\\)?" "\n\\(g\\)"))
  (dolist (gap '(1 4 5 6 10))
    (par-la-row (format "gap %d %S" gap re) "ab\ncdef\ngh"
                (lambda () (goto-char gap) (insert "Z") (delete-char -1) (goto-char 4)
                  (par-la-thrice re)))))
(par-la-row "thrice-eob" "ab" (lambda () (goto-char 3) (list (par-la-thrice "$") (par-la-thrice "a"))))
(par-la-row "thrice-multibyte" "あいうえおかき"
            (lambda () (goto-char 3) (list (par-la-thrice "う\\(え\\)お") (par-la-thrice "...$") (par-la-thrice "[^x]+"))))
(par-la-row "thrice-multibyte-gap" "あいうえおかき"
            (lambda () (goto-char 5) (insert "Z") (delete-char -1) (goto-char 3)
              (list (par-la-thrice "うえ\\(お\\)") (par-la-thrice "[^x]+\\'"))))
(par-la-row "thrice-fold" "FooBar"
            (lambda () (mapcar (lambda (fold) (let ((case-fold-search fold)) (par-la-thrice "foo\\(bar\\)")))
                               '(t nil t nil))))
(par-la-row "thrice-unibyte" "abc" (lambda () (set-buffer-multibyte nil) (goto-char 1) (par-la-thrice "a\\(b\\)c")))
(par-la-row "aset-after-warm" "abc"
            (lambda () (let ((re (copy-sequence "a\\(b\\)d")))
                         (list (par-la-thrice re) (progn (aset re 6 ?c) (par-la-thrice re))
                               (progn (aset re 0 ?x) (par-la-thrice re))))))
(par-la-row "fresh-strings" "abcabc"
            (lambda () (let (out) (dotimes (i 4 (nreverse out))
                                    (push (looking-at (concat "a" (if (< i 2) "bc" "bx"))) out)))))
(par-la-row "case-table" "ABC"
            (lambda () (let ((case-fold-search t) (table (copy-sequence (standard-case-table))))
                         (list (par-la-thrice "abc")
                               (progn (set-case-syntax-pair ?A ?q table) (set-case-table table) (par-la-thrice "abc"))
                               (par-la-thrice "qbc")
                               (progn (set-case-table (standard-case-table)) (par-la-thrice "abc"))))))
(par-la-row "syntax-warm" "ab_cd x"
            (lambda () (let ((one (make-syntax-table)) (two (make-syntax-table)))
                         (modify-syntax-entry ?_ "w" two)
                         (mapcar (lambda (table) (set-syntax-table table) (par-la-thrice "[[:word:]]+\\(_\\)?"))
                                 (list one two one)))))
(par-la-row "warm-inhibit" "abc"
            (lambda () (par-la-thrice "a\\(b\\)") (set-match-data '(2 3))
              (list (looking-at "a\\(b\\)" t) (looking-at-p "a\\(b\\)") (match-data t)
                    (let ((inhibit-changing-match-data t)) (looking-at "a\\(b\\)")) (match-data t))))
(par-la-row "warm-non-string" "abc" (lambda () (looking-at 5)))
(par-la-row "warm-arity" "abc" (lambda () (condition-case e (looking-at) (wrong-number-of-arguments (car e)))))
(par-la-row "warm-spaces" "a   b"
            (lambda () (list (par-la-thrice "a b") (let ((search-spaces-regexp " +")) (par-la-thrice "a b"))
                             (par-la-thrice "a b"))))
;; Calls the native route declines after the memo knows the regexp, through
;; byte code, `funcall', `apply' and `mapcar'.
(defun par-la-declined (re) (looking-at re))
(byte-compile 'par-la-declined)
(par-la-row "declined-warm" "  (foo bar)"
            (lambda () (list (par-la-thrice "\\s-*(") (par-la-thrice "\\s-*\\(x\\)")
                             (progn (goto-char 4) (par-la-thrice "\\_<foo\\_>")))))
(par-la-row "declined-compiled" "  (foo)"
            (lambda () (let (out) (dotimes (_ 3 (nreverse out))
                                    (push (list (par-la-declined "\\s-*(") (mapcar (lambda (x) (if (bufferp x) (quote buf) x)) (match-data t))) out)))))
(par-la-row "declined-funcall" "  (foo)"
            (lambda () (let (out) (dotimes (_ 3 (nreverse out))
                                    (push (list (funcall #'looking-at "\\s-*(")
                                                (apply #'looking-at (list "\\s-*("))
                                                (mapcar #'looking-at (list "\\s-*(" "x"))
                                                (mapcar (lambda (x) (if (bufferp x) (quote buf) x)) (match-data t)))
                                          out)))))
(par-la-row "declined-inhibit" "  (foo)"
            (lambda () (par-la-thrice "\\s-*(") (set-match-data '(2 3))
              (list (looking-at "\\s-*(" t) (looking-at-p "\\s-*(") (match-data t))))
(par-la-row "declined-errors" "abc"
            (lambda () (list (condition-case e (par-la-declined 5) (error e))
                             (condition-case e (par-la-declined "\\(") (error (car e)))
                             (condition-case e (par-la-declined "\\(") (error (car e)))
                             (condition-case e (funcall #'looking-at "a" nil nil)
                               (wrong-number-of-arguments (car e))))))
;; Narrowed buffers on the memoized route: the accessible portion is the
;; subject, with multibyte text before it and the gap before, inside and after.
(dolist (re '("^う" "\\`う\\(え\\)\\(x\\)?" "え\\(お\\)$" "\\`" "$" "\\'" "[^x]+\\'"
              "うえ\\(お\\)\\'" ".\\(.\\)\\1?" "x" "^$"))
  (dolist (gap '(1 2 3 4 5 6 9))
    (par-la-row (format "narrow-thrice %d %S" gap re) "あい\nうえお\nかき"
                (lambda () (goto-char gap) (insert "Z") (delete-char -1)
                  (narrow-to-region 4 7)
                  (mapcar (lambda (at) (goto-char at) (par-la-thrice re)) '(4 5 7))))))
(dolist (re '("^ab" "b\\(c\\)$" "\\`abc\\'" "\\(?:ab\\)*" "[a-z]+$" "c\\'"))
  (dolist (bounds '((1 4) (4 7) (2 3) (7 7)))
    (par-la-row (format "narrow-ascii %S %S" bounds re) "abcabc"
                (lambda () (apply #'narrow-to-region bounds) (goto-char (point-min))
                  (par-la-thrice re)))))
(par-la-row "narrow-fold" "xxFooBar"
            (lambda () (narrow-to-region 3 9) (goto-char 3)
              (mapcar (lambda (fold) (let ((case-fold-search fold)) (par-la-thrice "\\`foo\\(bar\\)\\'")))
                      '(t nil t))))
(par-la-row "narrow-unibyte" "xabcx"
            (lambda () (set-buffer-multibyte nil) (narrow-to-region 2 5) (goto-char 2)
              (par-la-thrice "\\`a\\(b\\)c\\'")))
(par-la-row "narrow-rewiden" "abcdef"
            (lambda () (list (progn (narrow-to-region 3 5) (goto-char 3) (par-la-thrice "cd\\'"))
                             (progn (widen) (goto-char 3) (par-la-thrice "cd\\'"))
                             (progn (narrow-to-region 2 6) (goto-char 3) (par-la-thrice "cde\\'")))))
;; Memo rows: both fold settings of one regexp, fresh equal strings, more
;; regexps than rows, and a regexp changed after its first use.
(defun par-la-md ()
  (mapcar (lambda (x) (if (bufferp x) 'buf x)) (match-data t)))
(par-la-row "rows-fold-alternate" "FooBar"
            (lambda () (let (out)
                         (dotimes (i 8 (nreverse out))
                           (let ((case-fold-search (= (logand i 1) 0)))
                             (push (list (looking-at "foo\\(bar\\)") (par-la-md)) out)
                             (set-match-data nil))))))
(par-la-row "rows-fresh-equal" "abcabc"
            (lambda () (let (out)
                         (dotimes (_ 6 (nreverse out))
                           (push (list (looking-at (concat "a\\(b" "c\\)")) (par-la-md)) out)))))
(par-la-row "rows-rotation" "k0123456789"
            (lambda () (let (out)
                         (dotimes (pass 3 (nreverse out))
                           (let ((hits 0) (sum 0))
                             (dotimes (i 700)
                               (when (looking-at (format (if (= (logand i 1) 0) "k\\(0\\)?%s" "x%s")
                                                         (make-string (% i 9) ?.) ))
                                 (setq hits (1+ hits) sum (+ sum (match-end 0))))
                               (when (looking-at (format "k0\\|z%d" i))
                                 (setq hits (1+ hits) sum (+ sum (match-end 0)))))
                             (push (list pass hits sum) out))))))
(par-la-row "rows-aset" "abc"
            (lambda () (let ((re (copy-sequence "a\\(b\\)c")) (out nil))
                         (push (list (looking-at re) (par-la-md)) out)
                         (push (list (looking-at re) (par-la-md)) out)
                         (aset re 3 ?x)
                         (push (list (looking-at re) (looking-at "a\\(b\\)c") (par-la-md)) out)
                         (aset re 3 ?b)
                         (push (list (looking-at re) (par-la-md)) out)
                         (nreverse out))))
;;; par-looking-at.el ends here
