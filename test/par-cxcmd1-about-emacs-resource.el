;; -*- lexical-binding: t; -*-
(setenv "EMACSDATA" nil)
(setq emacs-build-time (encode-time 0 0 0 1 1 2000 t))
(unless (subr-primitive-p (symbol-function 'call-interactively))
  (let ((inhibit-message t))
    (load (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el" (file-name-directory load-file-name)) nil t t))
  (nemacs-runtime-dump-reinit--relocate-tree)
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../packages/emacs-lib-core/src/emacs-c-vars-gnu.el"
                       (file-name-directory load-file-name)))
    (re-search-forward "^(if (boundp 'emacs-copyright)")
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "about-emacs")
(command-sweep-main)
