;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(require 'simple)
(with-temp-buffer
  (insert "alpha  beta")
  (goto-char 8)
  (set-match-data nil)
  (cycle-spacing)
  (princ (format "text=%S match=%S\n" (buffer-string) (match-data t))))
