;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                  (file-name-directory load-file-name)))
        form)
    (with-temp-buffer
      (insert-file-contents source)
      (search-forward "(defun nelisp--helper-describe-bindings-preserve-point")
      (goto-char (match-beginning 0))
      (setq form (read (current-buffer))))
    (eval form t)))
(require 'helper)
(when (fboundp 'nelisp-ec-buffer-p)
  (unless (advice-member-p #'nelisp--helper-describe-bindings-preserve-point
                           'Helper-describe-bindings)
    (advice-add 'Helper-describe-bindings :around
                #'nelisp--helper-describe-bindings-preserve-point)))
(with-temp-buffer
  (insert "alpha beta\ngamma delta\n")
  (goto-char (point-min))
  (let ((unread-command-events '(?x)))
    (call-interactively 'Helper-describe-bindings))
  (princ (format "point=%S\n" (point))))
