;;; par-treesit-mode-load.el --- tree-sitter modes load without the library  -*- lexical-binding: t; -*-
(dolist (library '(mhtml-ts-mode php-ts-mode))
  (princ (format "%s %S\n" library
                 (condition-case err (require library) (error err)))))
