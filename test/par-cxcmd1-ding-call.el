;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-buffer-p)
  (fmakunbound 'ding)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-stub.el"
                               (file-name-directory load-file-name))))
(ding t)
