;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (fmakunbound (quote internal-set-lisp-face-attribute))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-xfaces-1.el"
                               (file-name-directory load-file-name)))
  (let ((file (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory load-file-name)))
        (form nil))
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (when (search-forward "(defun nelisp--lface-from-face-name-no-resolve" nil t)
        (goto-char (match-beginning 0))
        (setq form (read (current-buffer)))))
    (eval form t)))
(load (expand-file-name "../tools/ai/command-sweep.el" (file-name-directory load-file-name)) nil t)
(setenv "COMMAND_SWEEP_CHILD" "set-face-background")
(command-sweep-main)
