;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-fileio-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(setenv "COMMAND_SWEEP_CHILD" "describe-current-display-table")
(load (expand-file-name "../tools/ai/command-sweep.el"
                         (file-name-directory load-file-name)) nil t t)
(command-sweep-main)
