;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defun advice-remove" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (unless form (error "advice-remove definition not found"))
    (fmakunbound 'advice-remove)
    (eval form t)))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "advice-remove")
(command-sweep-main)
