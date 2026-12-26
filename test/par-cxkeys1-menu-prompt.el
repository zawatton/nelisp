;;; par-cxkeys1-menu-prompt.el --- Easy-menu prompt shape -*- lexical-binding: t; -*-

(require 'easymenu)
(let ((menu (easy-menu-create-menu "Sample" (list ["Go" ignore :help "Help text"]))))
  (prin1 (list (keymapp menu) (keymap-prompt menu) menu)))
(princ "\\n")
