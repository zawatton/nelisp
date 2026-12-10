;;; ir-ind-subr-row.el --- Reindent left-aligned subr.el -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-ind-subr (n)
  (setq selfgate-syntax-entry-text (selfgate-syntax-entry-subr-slice t))
  (selfgate-syntax-entry-run
   n '(with-temp-buffer
        (emacs-lisp-mode)
        (insert selfgate-syntax-entry-text)
        (indent-region (point-min) (point-max))
        0)))
