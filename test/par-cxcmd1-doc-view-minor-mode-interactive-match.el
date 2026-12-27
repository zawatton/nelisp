;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (defvar emacs-buffer-builtins--edit-gate nil)
  (fmakunbound 'base64-decode-region)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-fns-1.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'translate-region-internal)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-editfns-2.el"
                               (file-name-directory load-file-name)))
  (fmakunbound 'transpose-subr)
  (fmakunbound 'transpose-subr-1)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(setenv "COMMAND_SWEEP_CHILD" "doc-view-minor-mode")
(load (expand-file-name "../tools/ai/command-sweep.el"
                         (file-name-directory load-file-name)) nil t t)
(command-sweep-main)
