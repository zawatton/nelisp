;;; par-regexp-anchored-class-hit.el --- Match data from anchored classes  -*- lexical-binding: t; -*-

(dolist (fold '(nil t))
  (let ((case-fold-search fold))
    (dolist (pattern '("\\`[[:alnum:]]" "\\`[[:alpha:]]" "\\`[[:digit:]]" "\\`[[:xdigit:]]"))
      (dolist (subject (list "abc" "" "é" (unibyte-string 255) "9a" "%x"))
        (let* ((hit (string-match pattern subject))
               (saved (match-data t)))
          (prin1 (list 'class fold pattern (string-to-list subject)
                       hit (and hit saved)
                       (string-match-p pattern "a") (equal saved (match-data t))))
          (terpri))))))

(with-temp-buffer
  (insert "x abc")
  (goto-char 1)
  (search-forward "x")
  (let ((pattern "\\`[[:alnum:]]"))
    (let ((inhibit-changing-match-data t))
      (prin1 (list 'preserved (string-match pattern "a") (match-beginning 0) (match-end 0)))
      (terpri))
    (prin1 (list 'published (string-match pattern "a") (match-data t)))
    (terpri)))
