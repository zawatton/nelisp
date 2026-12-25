;;; par-regexp-narrowed-long.el --- long matches in a narrowed buffer -*- lexical-binding: t; -*-
;; A match over thousands of characters in a narrowed buffer used to fail with
;; `excessive-lisp-nesting'; a long Org table cell could not be parsed.
(defun par-nl-try (fn regexp)
  (condition-case err
      (let ((value (pcase fn
                     ('looking-at (looking-at regexp))
                     ('forward (re-search-forward regexp nil t))
                     ('backward (goto-char (point-max)) (re-search-backward regexp nil t)))))
        (list value (point) (and value (match-data t))))
    (error (car err))))

(dolist (fn '(looking-at forward backward))
  (dolist (edge '(start end))
    (dolist (regexp '("[ \t]*\\(.*?\\)[ \t]*\\(?:|\\|$\\)" "\\(.*?\\)|" "\\(.*\\)|"
                      "\\(?:x\\|y\\)*" "x*?|" "\\(?:.\\)*?|" "\\(\\w*\\) |" "\\=x*"))
      (dolist (size '(1000 4096 8000 30000))
        (with-temp-buffer
          (insert "top |" (make-string size ?x) " |\nend\n")
          (goto-char 6)
          (narrow-to-region (if (eq edge 'start) 6 2) (line-end-position))
          (princ (format "%s %s %S %d %S\n" fn edge regexp size (par-nl-try fn regexp))))))))

;; A far larger region than the match, and an edit between two matches.
(with-temp-buffer
  (dotimes (_ 9000) (insert "0123456789 abcdefghij 0123456789 abcdefghij 0123456789 abcdefghij\n"))
  (insert "|" (make-string 9000 ?X) "|\n")
  (let ((bar (- (point-max) 9002)) (case-fold-search t))
    (narrow-to-region 2 (1- (point-max)))
    (goto-char bar)
    (princ (format "far %S\n" (par-nl-try 'looking-at "x*?|")))
    (insert "x")
    (goto-char bar)
    (princ (format "far edited %S\n" (par-nl-try 'looking-at "x*?|")))))
;;; par-regexp-narrowed-long.el ends here
