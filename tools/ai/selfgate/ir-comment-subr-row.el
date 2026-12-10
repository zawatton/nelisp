;;; ir-comment-subr-row.el --- Comment the first part of subr.el -*- lexical-binding: t; -*-
(load (expand-file-name "syntax-entry-fixtures.el" (file-name-directory load-file-name)) nil t t)

(defun selfgate-comment-subr (n)
  (require 'newcomment)
  (setq selfgate-syntax-entry-text (selfgate-syntax-entry-subr-slice nil))
  (selfgate-syntax-entry-run
   n '(with-temp-buffer
        (emacs-lisp-mode)
        (insert selfgate-syntax-entry-text)
        (comment-region (point-min) (point-max))
        0)))
