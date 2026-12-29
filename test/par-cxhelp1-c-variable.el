;;; par-cxhelp1-c-variable.el --- C variable source metadata parity -*- lexical-binding: t; -*-

(when (fboundp 'nelisp--write-stdout-bytes)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-help.el"
                               (file-name-directory load-file-name))))

(princ (format "%s\n" (find-lisp-object-file-name 'track-mouse 'defvar)))
