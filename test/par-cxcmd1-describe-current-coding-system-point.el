;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(with-temp-buffer
  (insert "alpha beta\ngamma delta\n")
  (goto-char (point-min))
  (call-interactively 'describe-current-coding-system)
  (princ (format "POINT=%S\n" (point))))
