;;; par-cxkeys1-specialmap.el --- Special mode suppressed key bindings -*- lexical-binding: t; -*-

(dolist (key '("-" "0" "1" "2" "3" "4" "5" "6" "7" "8" "9"
               [remap self-insert-command]))
  (princ (format "%S => %S\n" key (lookup-key special-mode-map key))))
