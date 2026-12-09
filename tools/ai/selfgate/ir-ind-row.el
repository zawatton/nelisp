;;; ir-ind-row.el --- Indent the first 8,000 characters of subr.el  -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-ind (n)
  (selfgate-syntax-entry-elisp)
  (selfgate-syntax-entry-run
   n '(with-temp-buffer
        (emacs-lisp-mode)
        (insert (substring selfgate-syntax-entry-text 0 8000))
        (indent-region (point-min) (point-max)) 0)))
