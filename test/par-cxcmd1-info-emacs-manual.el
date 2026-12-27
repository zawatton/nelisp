;; -*- lexical-binding: t; -*-
(require 'info)
(info-initialize)
(unless (subr-primitive-p (symbol-function 'call-interactively))
  (let ((inhibit-message t))
    (load (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el" (file-name-directory load-file-name)) nil t t))
  (nemacs-runtime-dump-reinit--relocate-tree))
(let ((inhibit-message t))
  (load (expand-file-name "../tools/ai/command-sweep.el"
                          (file-name-directory load-file-name)) nil t))
(setenv "COMMAND_SWEEP_CHILD" "info-emacs-manual")
(command-sweep-main)
