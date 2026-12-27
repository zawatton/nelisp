;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (defvar emacs-buffer-builtins--edit-gate nil)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-edit-builtins.el"
                               (file-name-directory load-file-name))))
(unless (fboundp 'capitalized-words-mode)
  (require 'subword))
(with-temp-buffer
  (insert "EmacsFrameClass")
  (goto-char (point-min))
  (call-interactively #'capitalized-words-mode)
  (forward-word 1)
  (princ (format "SUBWORD %S WORD-END %S\n" subword-mode (point))))
