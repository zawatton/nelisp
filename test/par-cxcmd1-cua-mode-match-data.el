;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(require 'cua-base)
(with-temp-buffer
  (insert "alpha beta\ngamma delta\n")
  (goto-char 1)
  (set-match-data nil)
  (let ((inhibit-message t)) (call-interactively 'cua-mode))
  (princ (format "MATCH=%S\n" (match-data))))
