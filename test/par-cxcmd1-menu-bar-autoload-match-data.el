;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (let ((file (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defun nelisp--autoload-do-load-1" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (eval form t)))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "menu-bar-showhide-fringe-ind-box")
(command-sweep-main)
