;;; par-regexp-ascii-preimages.el --- ASCII ranges against wide targets -*- lexical-binding: t; -*-
(defvar nlre--nat-have)
(defvar nlre--nat-cls-enable)
(dolist (lisp-route '(nil t))
  (let ((nlre--nat-have (and (not lisp-route) (boundp 'nlre--nat-have) nlre--nat-have))
        (nlre--nat-cls-enable (and (not lisp-route) (boundp 'nlre--nat-cls-enable) nlre--nat-cls-enable)))
    (dolist (fold '(nil t))
      (let ((case-fold-search fold))
        (dolist (re '("[A-Za-z0-9*]+" "[^A-Za-z0-9*]+" "[a-z[:alpha:]]+"
                      "[a-z[:digit:]]+" "[[:upper:]]+" "[\000-\177]+" "[A-Zé]+"))
          (dolist (text '("本文" "Kſİ" "éΣ" "aあb" "あ123" "*漢" "あ!"))
            (let ((hit (string-match re text)))
              (prin1 (list lisp-route fold (append re nil) text hit
                           (and hit (match-data t)))) (terpri))))))))
(with-temp-buffer
  (let ((table (copy-case-table (standard-case-table))))
    (set-case-table table)
    (aset table ?A ?あ)
    (aset table ?あ ?あ)
    (let ((case-fold-search t))
      (dolist (re '("[A-Z]+" "[^A-Z]+" "[A-Z[:digit:]]+"))
        (dolist (text '("あ" "Aあ!" "あ123"))
          (let ((hit (string-match re text)))
            (prin1 (list 'custom re text hit (and hit (match-data t)))) (terpri)))))))
