;;; ir-uncomment-subr-row.el --- Uncomment the first part of subr.el -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-uncomment-subr (n)
  (require 'newcomment)
  (setq selfgate-syntax-entry-text
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert (selfgate-syntax-entry-subr-slice nil))
          (comment-region (point-min) (point-max))
          (buffer-string)))
  (selfgate-syntax-entry-run
   n '(with-temp-buffer
        (emacs-lisp-mode)
        (insert selfgate-syntax-entry-text)
        (uncomment-region (point-min) (point-max))
        0)))
