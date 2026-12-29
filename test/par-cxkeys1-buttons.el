;;; par-cxkeys1-buttons.el --- Button buffer keymap compatibility -*- lexical-binding: t; -*-

(require 'button)
(dolist (key '("TAB" "ESC TAB" "<backtab>"))
  (princ (format "%s => %S\n" key
                 (lookup-key button-buffer-map (kbd key)))))
