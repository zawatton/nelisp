;;; par-easy-menu-command.el --- the command `easy-menu-define' makes -*- lexical-binding: t; -*-

(require 'easymenu)
(require 'dired)
(easy-menu-define par-menu nil "Doc." '("Par" ["A" ignore t]))
(dolist (command '(par-menu dired-mode-subdir-menu occur-menu-map text-mode-menu
                   emacs-lisp-mode-menu lisp-mode-menu isearch-menu-bar-map))
  (prin1 (list command (interactive-form command)
               (func-arity (indirect-function command))
               (commandp command)))
  (terpri))
