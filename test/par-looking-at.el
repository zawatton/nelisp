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
;;; par-looking-at.el ends here
