;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(when (fboundp 'nelisp-ec-buffer-p)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-c-vars-gnu.el" (file-name-directory load-file-name)) nil t))
(setenv "COMMAND_SWEEP_CHILD" "quoted-insert")
(command-sweep-main)
