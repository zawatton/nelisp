;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p)) (fmakunbound (quote called-interactively-p)) (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-subr-extras.el" (file-name-directory load-file-name))) (fmakunbound (quote funcall-interactively)) (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el" (file-name-directory load-file-name))) (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el" (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "savehist-mode")
(setq savehist-file "/tmp/cxcmd1-savehist")
(when (file-exists-p savehist-file) (delete-file savehist-file))
(command-sweep-main)
(remove-hook 'kill-emacs-hook 'savehist-autosave)
