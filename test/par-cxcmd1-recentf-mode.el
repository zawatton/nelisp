;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
                               (file-name-directory load-file-name))))
(setq recentf-save-file "/tmp/cxcmd1-recentf")
(when (file-exists-p recentf-save-file)
  (delete-file recentf-save-file))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "recentf-mode")
(unwind-protect
    (command-sweep-main)
  (when (file-exists-p recentf-save-file)
    (delete-file recentf-save-file)))
