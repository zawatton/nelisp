;; -*- lexical-binding: t; -*-
(when (fboundp 'nelisp-ec-match-data)
  (load-file (expand-file-name "../packages/emacs-lib-core/src/emacs-fileio-builtins.el"
                               (file-name-directory load-file-name))))
(princ (format "CODING=%S\n"
               (list (default-value 'buffer-file-coding-system)
                     default-keyboard-coding-system
                     default-terminal-coding-system
                     default-process-coding-system
                     (keyboard-coding-system)
                     (terminal-coding-system))))
