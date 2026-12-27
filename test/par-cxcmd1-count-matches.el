;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'count-matches)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-replace.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "count-matches")
(command-sweep-main)
