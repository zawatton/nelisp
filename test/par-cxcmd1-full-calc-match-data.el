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
    (eval form t))
  (require 'calc)
  (let ((file (expand-file-name "lisp/calc/calc.el" (getenv "GNU_SRC")))
        forms)
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (dolist (name '(calc full-calc))
          (goto-char (point-min))
          (when (search-forward (format "(defun %s" name) nil t)
            (goto-char (match-beginning 0))
            (push (read (current-buffer)) forms))))
      (mapc (lambda (form) (eval form t)) (nreverse forms)))))
(load (expand-file-name "../tools/ai/command-sweep.el"
                        (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "full-calc")
(command-sweep-main)
