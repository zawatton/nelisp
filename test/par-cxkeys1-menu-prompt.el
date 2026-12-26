;;; par-cxkeys1-menu-prompt.el --- Easy-menu prompt shape -*- lexical-binding: t; -*-

(require 'easymenu)
(when (and (boundp 'easy-menu-converted-items-table)
           (hash-table-p easy-menu-converted-items-table))
  (clrhash easy-menu-converted-items-table))
(let ((menu (easy-menu-create-menu "Sample" (list ["Go" ignore :help "Help text"] "---" ["Toggle" ignore :style toggle :selected t :help "Toggle help"]))))
  (prin1 (list (keymapp menu) (keymap-prompt menu) menu)))
(princ "\\n")
