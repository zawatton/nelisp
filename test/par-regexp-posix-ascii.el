;;; par-regexp-posix-ascii.el --- ASCII bitmap and wide POSIX fallback -*- lexical-binding: t; -*-

(dolist (case-fold-search '(nil t))
  (dolist (class '("alnum" "alpha" "space" "word" "digit" "upper" "lower" "punct"))
    (dolist (negation '("" "^"))
      (let ((regexp (concat "\\`[" negation "[:" class ":]]")))
        (prin1 (list case-fold-search class negation))
        (dolist (text '("p" "P" "9" " " "." "_" "日" "é" "　"))
          (let* ((ascii (< (aref text 0) 128))
                 (variants (if ascii (list (string-make-unibyte text)
                                           (string-make-multibyte text))
                             (list text))))
            (dolist (subject variants)
              ;; A decline for either byte kind would reintroduce class setup
              ;; or Lisp matching on an ordinary ASCII string.
              (when (and ascii (fboundp 'nlre--nat-sm))
                (when (eq t (nlre--nat-sm regexp subject 0 nil t))
                  (error "ASCII bitmap declined %S on %S" regexp subject)))
              (set-match-data '(7 8))
              (let ((probe (string-match-p regexp subject))
                    (saved (match-data t))
                    (hit (string-match regexp subject)))
                (prin1 (list probe saved hit (and hit (match-data t)))))
              (with-temp-buffer
                (set-buffer-multibyte (multibyte-string-p subject))
                (insert subject)
                (goto-char (point-min))
                (let ((hit (re-search-forward regexp (point-max) t)))
                  (prin1 (and hit (list hit (match-beginning 0) (match-end 0)))))))))
        (terpri)))))

;; Space and word ASCII bitmaps depend on the syntax table. Switching the
;; table must invalidate a cached program even with the same pattern object.
(let ((ordinary (copy-syntax-table))
      (space (copy-syntax-table))
      (case-fold-search nil)
      (regexp "\\`[[:space:]]"))
  (modify-syntax-entry ?x " " space)
  (dolist (table (list ordinary space ordinary space))
    (with-syntax-table table
      (prin1 (list (string-match-p regexp "x") (string-match regexp "x")))
      (terpri))))

(with-syntax-table (copy-syntax-table)
  (let ((regexp "\\`[[:word:]]"))
    (dotimes (_ 2)
      (prin1 (string-match-p regexp "x"))
      (terpri)
      (modify-syntax-entry ?x ".")
      (prin1 (string-match-p regexp "x"))
      (terpri)
      (modify-syntax-entry ?x "w"))))
