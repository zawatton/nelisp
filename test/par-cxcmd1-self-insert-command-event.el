;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'self-insert-command)
  (with-temp-buffer
    (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el" (file-name-directory load-file-name)))
    (goto-char (point-min))
    (search-forward "(defun self-insert-command ")
    (backward-char (length "(defun self-insert-command "))
    (eval (read (current-buffer)))))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "self-insert-command")
(command-sweep-main)
