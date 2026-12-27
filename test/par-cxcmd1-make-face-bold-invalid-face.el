;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (fmakunbound (quote internal-set-lisp-face-attribute))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-xfaces-1.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "make-face-bold")
(command-sweep-main)
