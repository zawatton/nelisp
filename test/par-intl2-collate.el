;;; par-intl2-collate.el --- collation and version ordering -*- lexical-binding: t; -*-

(defvar par-intl2-words
  '("" "a" "A" "b" "B" "ab" "Ab" "aB" "a1" "a2" "a10" "a b" "a-b" "a_b" "é" "e" "É" "f" "z"
    "ß" "ss" "ẞ" "i" "I" "İ" "ı" "k" "K" "\u212a" "å" "\u212b" "ω" "\u2126" "θ" "ϴ"
    "中" "あ" "ア" "😀" "1.0" "1.0.1" "1.0~rc1" "1.02" "1.2" "foo12.gz" "foo2.gz" ".hidden"
    "#x#" "file~" "Σ" "σ" "ς"))

(defun par-intl2-bits (f)
  (let (rows)
    (dolist (a par-intl2-words)
      (let (row)
        (dolist (b par-intl2-words)
          (push (if (funcall f a b) ?1 ?0) row))
        (push (apply #'string (nreverse row)) rows)))
    (nreverse rows)))

(dolist (spec (list (cons "lessp" #'string-collate-lessp)
                    (cons "equalp" #'string-collate-equalp)
                    (cons "lessp-fold" (lambda (a b) (string-collate-lessp a b nil t)))
                    (cons "equalp-fold" (lambda (a b) (string-collate-equalp a b nil t)))
                    (cons "lessp-C" (lambda (a b) (string-collate-lessp a b "C.UTF-8" t)))
                    (cons "string<" #'string<)
                    (cons "version<" #'string-version-lessp)
                    (cons "ignore-case" #'string-equal-ignore-case)))
  (let ((i 0))
    (dolist (row (par-intl2-bits (cdr spec)))
      (princ (format "%s %d %s\n" (car spec) i row))
      (setq i (1+ i)))))

(princ (format "%S\n" (sort (copy-sequence par-intl2-words) #'string-collate-lessp)))
(princ (format "%S\n" (sort (copy-sequence par-intl2-words) #'string-version-lessp)))
(princ (format "%S\n" (list (string-collate-lessp 'a 'b) (string-collate-equalp 'a "a"))))
(dolist (v '("1.0" "1.0.0" "1.0pre1" "1.0beta" "1.0alpha2" "1.0.1-git" "22.8beta3" "1_2" "-1" "1.x" "" "1.0snapshot"))
  (princ (format "%S %S\n" v (condition-case e (version-to-list v) (error e)))))

;;; par-intl2-collate.el ends here
