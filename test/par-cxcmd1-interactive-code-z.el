;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                          (file-name-directory load-file-name)) nil t))
(require 'cl-lib)
(let ((selection-coding-system nil))
  (cl-letf (((symbol-function 'read-string)
             (lambda (&rest _args) "utf-8"))
            ((symbol-function 'read-from-minibuffer)
             (lambda (&rest _args) "utf-8"))
            ((symbol-function 'completing-read)
             (lambda (&rest _args) "utf-8")))
    (call-interactively 'set-selection-coding-system))
  (princ (format "selection-coding-system=%S\n" selection-coding-system)))
