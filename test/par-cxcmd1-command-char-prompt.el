;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                          (file-name-directory load-file-name)) nil t)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                          (file-name-directory load-file-name)) nil t))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "Buffer-menu-unmark-all-buffers")
(setenv "COMMAND_SWEEP_INPUT" "(?a)")
(command-sweep-main)
