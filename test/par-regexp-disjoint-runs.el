;;; par-regexp-disjoint-runs.el --- Greedy runs and continuations -*- lexical-binding: t; -*-
(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (regexp '("[[:alnum:]]+ [[:alpha:]]+$" "[[:alnum:]]* [[:alpha:]]+$"
                      "[[:alpha:]]+x" "[[:alpha:]]+!" "[[:alpha:]]+\\( !\\)"
                      "[[:alpha:]]+\\b!" "[[:alpha:]]+\\'" "[[:alpha:]]+\\(?: !\\|x\\)"
                      "[[:alpha:]]\\{1,3\\}!" "[[:alpha:]]+?!"))
      (dolist (text '("abc def 漢字 end" "漢字かな!" "abcx" "abc!" "abc !" " !" "abc" "Kx!"))
        (let ((hit (string-match regexp text)))
          (prin1 (list fold regexp text hit (and hit (match-data t)))) (terpri))))))
;; Search starts inside a run, raw bytes, mutable canonical tables, and bounds.
(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (text (list "aa bb cc!" "漢字かな abc!" (unibyte-string 97 97 32 233 33)))
      (dolist (re '("[[:alpha:]]+ [[:alpha:]]+!" "[[:alpha:]]* [[:alpha:]]+!"
                    "a+b" ".+\n"))
        (dotimes (start (1+ (length text)))
          (let ((hit (string-match re text start)))
            (prin1 (list fold (append text nil) (append re nil) start hit (and hit (match-data t)))) (terpri)))))))
(with-temp-buffer
  (insert "aa bb cc!")
  (dolist (bound '(3 6 9 10))
    (goto-char 1)
    (let ((hit (re-search-forward "[[:alpha:]]+ [[:alpha:]]+!" bound t)))
      (prin1 (list 'bound bound hit (and hit (match-data t)))) (terpri))))
(with-temp-buffer
  (let ((table (copy-case-table (standard-case-table))))
    (set-case-table table)
    (dolist (pair '((32 . 97) (97 . 97))) (aset table (car pair) (cdr pair)))
    (let ((case-fold-search t))
      (dolist (text '("aaa bb!" "aaa!" "aa bb cc!"))
        (let ((hit (string-match "[[:alpha:]]+ [[:alpha:]]+!" text)))
          (prin1 (list 'custom text hit (and hit (match-data t)))) (terpri))))))
;; End assertions allow no shorter split except when the loop can eat newline.
(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (re '("[[:alpha:]]+$" "[[:alpha:]]+\\'" ".+$" ".+\\'"
                  "[^!]+$" "[^!]+\\'" "[a\n]+$" "[a\n]+\\'"))
      (dolist (text '("abc\nxyz!" "aaa\naaa" "漢字\nかな!" "\naaa\n"))
        (dolist (start '(0 1 2))
          (let ((hit (string-match re text start)))
            (prin1 (list 'end-assertion fold (append re nil) (append text nil)
                         start hit (and hit (match-data t)))) (terpri)))))))
;; Exercise the Lisp matcher even when the native VM accepts the ASCII case.
(defvar nlre--nat-have)
(defvar nlre--nat-cls-enable)
(let ((nlre--nat-have nil) (nlre--nat-cls-enable nil))
  (dolist (re '("[[:alpha:]]+ [[:alpha:]]+$" "[[:alpha:]]+\\(\\'\\)"
                "[[:alpha:]]+\\($\\)" "[^!]+$" "[^!]+\\($\\)\n" ".+\\'"))
    (dolist (text '("aaa bbb" "漢字 abc!" "aaa\nbbb!" "aaa\naaa"))
      (dolist (start '(0 1 2))
        (let ((hit (string-match re text start)))
          (prin1 (list 'lisp-route (append re nil) (append text nil) start hit
                       (and hit (match-data t)))) (terpri))))))
