;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'kill-matching-lines)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-replace.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "kill-matching-lines")
(command-sweep-main)
