;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'substitute-command-keys)
  (load-file (expand-file-name "../lisp/nelisp-substitute-command-keys.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'ding)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                               (file-name-directory load-file-name))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "Helper-help")
(command-sweep-main)
