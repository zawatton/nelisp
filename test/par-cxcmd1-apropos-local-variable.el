;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (makunbound 'abbrev-mode)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-parity-vars3.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "apropos-local-variable")
(setq command-sweep-minibuffer-answers '("abbrev-mode"))
(command-sweep-main)
