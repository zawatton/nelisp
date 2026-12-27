;; -*- lexical-binding: t; -*-
(setenv "EMACSDATA" nil)
(require 'help)
(unless (subr-primitive-p (symbol-function 'call-interactively))
  (let ((inhibit-message t))
    (load-file (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el" (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents
     (expand-file-name "../scripts/nemacs-runtime-dump-reinit.el" (file-name-directory load-file-name)))
    (dolist (name '(nemacs-runtime-dump-reinit--view-help-file-reset-locals
                    nemacs-runtime-dump-reinit--install-view-help-file-advice))
      (goto-char (point-min))
      (re-search-forward (format "^(defun %s" name))
      (goto-char (match-beginning 0))
      (eval (read (current-buffer)) t)))
  (nemacs-runtime-dump-reinit--relocate-tree)
  (nemacs-runtime-dump-reinit--install-view-help-file-advice))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "view-emacs-debugging")
(command-sweep-main)
