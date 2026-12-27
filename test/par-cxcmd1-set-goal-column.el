;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (load-file (expand-file-name
              "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
              (file-name-directory load-file-name)))
  (advice-remove 'substitute-command-keys
                 #'emacs-keymap-builtins--substitute-command-keys)
  (advice-add 'substitute-command-keys :around
              #'emacs-keymap-builtins--substitute-command-keys))
(when (fboundp 'nelisp-ec-buffer-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "set-goal-column")
(command-sweep-main)
