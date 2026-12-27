;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defun center-line" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (unless form (error "center-line definition not found"))
    (fmakunbound 'center-line)
    (eval form t)))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "center-line")
(command-sweep-main)
