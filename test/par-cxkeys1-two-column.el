;;; par-cxkeys1-two-column.el --- Two-column prefix bindings -*- lexical-binding: t; -*-

(princ (format "two-column-bindings=%S\n"
               (mapcar (lambda (key) (cons key (key-binding (kbd key))))
                       '("C-x 6 2" "C-x 6 b" "C-x 6 s"
                         "<f2> 2" "<f2> b" "<f2> s"))))
(princ (format "two-column-where=%S\n"
               (sort (mapcar #'key-description
                             (where-is-internal '2C-two-columns global-map))
                     #'string<)))
(princ (format "two-column-lookup=%S parent=%S\n"
               (mapcar (lambda (key) (lookup-key 2C-mode-map (kbd key)))
                       '("2" "<f2>" "b" "s"))
               (keymap-parent 2C-mode-map)))
(princ (format "abbrev-jumps=%S\n"
               (mapcar (lambda (key) (key-binding (kbd key)))
                       '("C-x a n" "C-x a p"))))
