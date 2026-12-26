;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (fmakunbound (quote describe-vector))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-census-other-w301.el" (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "describe-buffer-case-table")
(command-sweep-main)
