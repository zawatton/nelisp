;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-keymap-builtins.el"
                                (file-name-directory load-file-name)))
        form)
    (with-temp-buffer
      (insert-file-contents file)
      (search-forward "(defun emacs-keymap-builtins--substitute-command-keys")
      (goto-char (match-beginning 0))
      (setq form (read (current-buffer))))
    (eval form t)))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "set-goal-column")
(command-sweep-main)
