;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                          (file-name-directory load-file-name)) nil t))
(defun cxcmd1-read-region (beg end)
  (interactive "R")
  (princ (format "beg=%S end=%S\n" beg end)))
(with-temp-buffer
  (insert "alpha beta\n")
  (goto-char 6)
  (set-mark 1)
  (setq mark-active t)
  (let ((transient-mark-mode t))
    (call-interactively 'cxcmd1-read-region)))
