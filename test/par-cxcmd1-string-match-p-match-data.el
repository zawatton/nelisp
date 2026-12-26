;; -*- lexical-binding: t; -*-
(when (and (fboundp 'nelisp-ec-match-data) load-file-name)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-fns.el"
                           (file-name-directory load-file-name)) nil t))
(defun string-match-p (regexp string &optional start)
  "Phase 4 B polyfill: predicate variant of `string-match'.
Returns t / nil and preserves match data."
  (and (save-match-data (string-match regexp string start t)) t))
(set-match-data nil)
(let ((matched (string-match-p "\\(ab\\)" "abc")))
  (princ (format "matched=%S match=%S\n" matched (match-data t))))
(set-match-data nil)
(custom-load-symbol 'auto-compression-mode)
(princ (format "custom-load-match=%S\n" (match-data t)))
