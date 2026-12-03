;;; par-keymap-menu-reverse.el --- Reverse traversal of menu items -*- lexical-binding: t; -*-

(let* ((menu (make-sparse-keymap))
       (item '(menu-item "Item" par-keymap-menu-command)))
  (define-key menu [menu-bar item] item)
  (fset 'par-keymap-menu-parent menu)
  (let ((maps (list (cons 'keymap 'par-keymap-menu-parent))))
    (prin1 (list (where-is-internal 'par-keymap-menu-command maps)
                 (where-is-internal 'par-keymap-menu-command maps t)
                 (where-is-internal item maps nil t)))
    (terpri)))
