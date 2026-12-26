;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-c-vars-gnu.el"
                               (file-name-directory load-file-name))))
(call-interactively 'about-emacs)
(with-current-buffer "*About GNU Emacs*"
  (princ (buffer-substring-no-properties (point-min) (line-end-position))))
