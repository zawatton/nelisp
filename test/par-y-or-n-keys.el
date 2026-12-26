;;; par-y-or-n-keys.el --- the keys of `y-or-n-p' resolve through remapping  -*- lexical-binding: t; -*-
(let ((map (make-composed-keymap y-or-n-p-map query-replace-map)))
  (use-local-map map)
  (dolist (key '("y" "n" " " "q" "x"))
    (princ (format "%S %S %S %S\n" key (lookup-key map key) (key-binding key)
                   (command-remapping 'skip nil map)))))
