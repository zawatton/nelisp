;;; par-regexp-packed-match.el --- Native whole-match register lifetime -*- lexical-binding: t; -*-

(defvar nlre--last-caps)

(let ((case-fold-search t))
  (let* ((first (string-match "fox" "a FOX"))
         (packed (or (not (fboundp 'nelisp--rx-exec))
                     (fixnump nlre--last-caps)))
         (begin (match-beginning 0))
         (end (match-end 0))
         (group (match-beginning 1))
         (inhibited (string-match-p "fox" "xxxxfox"))
         (miss (string-match "fox" "x"))
         (saved (match-data t))
         (reuse (list 'placeholder))
         (reused (eq reuse (match-data t reuse)))
         (matched (match-string 0 "a FOX")))
    (match-data--translate 5)
    (save-match-data
      (string-match "new" "new"))
    (prin1 (list first packed begin end group inhibited miss saved reused reuse matched
                 (match-data t)
                 (string-match "\\(fox\\)" "a FOX")
                 (match-data t)))
    (terpri)))
