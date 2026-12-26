;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'set-face-attribute)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-faces.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-faces-builtins.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "modify-face")
(setenv "COMMAND_SWEEP_ANSWERS" "(\"default\")")
(command-sweep-main)
