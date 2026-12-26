;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el" (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents source)
      (goto-char (point-min))
      (search-forward "(defun easy-menu-do-define")
      (beginning-of-defun)
      (eval (read (current-buffer)) t))
    (easy-menu-do-define 'Buffer-menu-mode-menu nil "Buffer menu" '("Buffer-Menu"))))
(setenv "COMMAND_SWEEP_CHILD" "Buffer-menu-mode-menu")
(command-sweep-main)
