;;; par-replace-match-data.el --- match data after replace-match, as GNU adjusts it -*- lexical-binding: t; -*-
(defun prm-p (&rest x) (prin1 x) (terpri))
(defun prm-ints () (match-data t))
(defun prm-run (text re from new &optional sub fixed literal)
  (with-temp-buffer
    (insert text) (goto-char from) (looking-at re)
    (let ((before (prm-ints)))
      (replace-match new fixed literal nil sub)
      (prm-p before (prm-ints) (point) (buffer-string)))))
(dolist (new '("" "Z" "longer text" "日本"))
  (prm-run "one\n5. two\nend\n" "\\([0-9]+\\. *\\)\\(tw\\)o" 5 new 1)
  (prm-run "one\n5. two\nend\n" "\\([0-9]+\\. *\\)\\(tw\\)o" 5 new 2)
  (prm-run "one\n5. two\nend\n" "\\([0-9]+\\. *\\)\\(tw\\)o" 5 new)
  (prm-run "abcdef" "\\(a\\(b\\)\\)\\(c\\)?\\(x\\)?d" 1 new 2)
  (prm-run "abcdef" "\\(a\\(b\\)\\)\\(c\\)?\\(x\\)?d" 1 new 3)
  (prm-run "abcdef" "a\\(\\)b" 1 new 1))
(prm-run "foo bar" "\\(foo\\) \\(bar\\)" 1 "\\2-\\1")
(prm-run "foo bar" "\\(foo\\) \\(bar\\)" 1 "\\2-\\1" 2 t t)
;; Twice on the same match: the second call sees the adjusted positions.
(with-temp-buffer
  (insert "5. two") (goto-char 1) (looking-at "\\([0-9]+\\. *\\)\\(two\\)")
  (replace-match "" nil nil nil 1) (goto-char (match-end 1)) (insert-before-markers "12. ")
  (prm-p (buffer-string) (prm-ints)))
(with-temp-buffer
  (insert "a1 b2") (goto-char 1) (re-search-forward "\\([a-z]\\)\\([0-9]\\) \\([a-z]\\)")
  (replace-match "LONG" t t nil 1) (replace-match "" t t nil 2) (replace-match "q" t t nil 3)
  (prm-p (buffer-string) (prm-ints)))
;; A string subject leaves the match data alone.
(string-match "\\(b\\)" "abc") (prm-p (replace-match "ZZ" t t "abc" 1) (match-data))
;; Org's list repair depends on it.
(require 'org) (require 'org-list)
(with-temp-buffer
  (let ((org-inhibit-startup t)) (org-mode)) (insert "1. one\n5. two\n   - [ ] sub\n9. three\n") (goto-char 1)
  (org-list-repair) (prm-p (buffer-string))
  (goto-char 1) (org-cycle-list-bullet) (prm-p (buffer-string))
  (goto-char 1) (end-of-line) (org-insert-item) (prm-p (buffer-string)))
