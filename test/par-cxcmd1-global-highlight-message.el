;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(require 'hilit-chg)
(when (get-buffer "*Messages*")
  (with-current-buffer "*Messages*"
    (let ((inhibit-read-only t)) (erase-buffer))))
(with-temp-buffer
  (let ((inhibit-message nil))
    (call-interactively 'global-highlight-changes-mode)))
(princ (format "MESSAGE=%S\n"
               (car (last (split-string
                           (with-current-buffer "*Messages*" (buffer-string))
                           "\n" t)))))
