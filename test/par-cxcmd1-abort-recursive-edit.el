;; -*- lexical-binding: t; -*-
(when (fboundp (quote nelisp-ec-buffer-p))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-minibuffer.el" (file-name-directory load-file-name)))
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el" (file-name-directory load-file-name))))
(condition-case err
    (call-interactively 'abort-recursive-edit)
  (error (princ (format "%S
" err))))
