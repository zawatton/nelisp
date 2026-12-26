;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((source (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el" (file-name-directory load-file-name))))
    (with-temp-buffer
      (insert-file-contents source)
      (goto-char (point-min))
      (dolist (name '(emacs-command-loop--buffer-prompt
                      emacs-command-loop--build-args))
        (goto-char (point-min))
        (search-forward (format "(defun %s" name))
        (beginning-of-defun)
        (eval (read (current-buffer)) t)))))
(setenv "COMMAND_SWEEP_CHILD" "kill-buffer")
(command-sweep-main)
