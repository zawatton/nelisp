;; -*- lexical-binding: t; -*-
(when (and (fboundp 'nelisp-ec-match-data) load-file-name)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-fns.el"
                           (file-name-directory load-file-name)) nil t))
(set-match-data nil)
(require 'cus-load)
(princ (format "require-match=%S\n" (match-data t)))
