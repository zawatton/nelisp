;;; -*- lexical-binding: t -*-
;; Searches whose class map is rebuilt when the syntax table changes: own
;; entries, a default, parents, and entries changed after a search; and
;; `looking-at-p', which leaves the match data alone.
(let* ((std (standard-syntax-table)) (copy (copy-syntax-table)) (child (make-syntax-table))
       (grand (make-syntax-table child)) (ranged (make-syntax-table)))
  (modify-syntax-entry ?_ "w" copy) (modify-syntax-entry ?- "w" child)
  (modify-syntax-entry ?+ "w" grand) (modify-syntax-entry '(?0 . ?9) "." ranged)
  (dolist (multibyte '(t nil))
   (with-temp-buffer
    (set-buffer-multibyte multibyte)
    (insert "alpha_beta-gamma+99 (x) \"s\" ; c\n")
    (dotimes (round 3)
     (dolist (entry (list (cons 'std std) (cons 'copy copy) (cons 'child child)
                          (cons 'grand grand) (cons 'ranged ranged)))
      (with-syntax-table (cdr entry)
       (dolist (re '("\\w+" "\\sw+" "\\_<.+?\\_>" "\\s." "\\S-+" "[[:alpha:]]+" "[[:word:]]+" "[^[:space:]]+" "[[:punct:]]+" "\\b" "\\s(" "\\s\"" "\\s<"))
        (goto-char 1)
        (let ((a (re-search-forward re nil t)) (b (and (match-beginning 0) (match-data t))))
          (goto-char 7)
          (set-match-data '(1 2))
          (prin1 (list round (car entry) multibyte re a b (looking-at-p re) (match-data t)
                       (progn (goto-char (point-max)) (re-search-backward re nil t))
                       (string-match re "a_b-c+9 (")))
          (terpri)))))
     (modify-syntax-entry ?a (if (= round 0) "." "w") child)
     (modify-syntax-entry ?p (if (= round 0) "_" "w") copy)))))
