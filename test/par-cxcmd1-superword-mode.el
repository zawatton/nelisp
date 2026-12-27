;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (defvar emacs-buffer-builtins--edit-gate nil)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                               (file-name-directory load-file-name))))
(unless (fboundp 'superword-mode)
  (require 'subword))
(with-temp-buffer
  (insert "foo_bar")
  (goto-char (point-min))
  (call-interactively #'superword-mode)
  (forward-word 1)
  (princ (format "SUPERWORD %S WORD-END %S\n" superword-mode (point))))
