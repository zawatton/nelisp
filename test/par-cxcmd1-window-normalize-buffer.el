;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-window-builtins.el"
                          (file-name-directory load-file-name)) nil t))
(condition-case err
    (window-normalize-buffer "cxcmd1-no-such-buffer")
  (error (princ (format "error=%S\n" err))))
