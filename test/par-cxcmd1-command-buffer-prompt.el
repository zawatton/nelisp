;; -*- lexical-binding: t; -*-
(load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                        (file-name-directory load-file-name)) nil t)
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "kill-buffer")
(command-sweep-main)
