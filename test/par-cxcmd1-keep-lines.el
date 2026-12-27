;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'delete-non-matching-lines)
  (fmakunbound 'keep-lines)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-replace.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_TEXT" "alpha beta\none two\n")
(setenv "COMMAND_SWEEP_CHILD" "keep-lines")
(command-sweep-main)
