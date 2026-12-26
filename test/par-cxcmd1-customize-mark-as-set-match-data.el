;; -*- lexical-binding: t; -*-
(require 'custom)
(when (fboundp 'nelisp-ec-buffer-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el" (file-name-directory load-file-name))))
(set-match-data nil)
(customize-mark-as-set 'debug-on-error)
(princ (format "match=%S\n" (match-data t)))
