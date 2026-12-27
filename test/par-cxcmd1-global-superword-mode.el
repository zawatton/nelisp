;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (defvar emacs-buffer-builtins--edit-gate nil)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                               (file-name-directory load-file-name))))
(unless (fboundp 'global-superword-mode)
  (require 'subword))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "global-superword-mode")
(command-sweep-main)
