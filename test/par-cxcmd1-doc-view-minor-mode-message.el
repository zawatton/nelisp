;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                               (file-name-directory load-file-name)))
  (load-file (expand-file-name "cxcmd1-require-current-owner.el"
                               (file-name-directory load-file-name))))
(require 'doc-view)
(when (get-buffer "*Messages*")
  (with-current-buffer "*Messages*"
    (let ((inhibit-read-only t)) (erase-buffer))))
(with-temp-buffer
  (let ((inhibit-message nil))
    (call-interactively 'doc-view-minor-mode)))
(princ (format "MESSAGES=%S\n"
               (and (get-buffer "*Messages*")
                    (with-current-buffer "*Messages*"
                      (split-string (buffer-substring-no-properties (point-min) (point-max)) "\n" t)))))
