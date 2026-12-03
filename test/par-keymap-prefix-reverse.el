;;; par-keymap-prefix-reverse.el --- Inherited prefix traversal -*- lexical-binding: t; -*-

(let ((first (make-sparse-keymap))
      (second (make-sparse-keymap)))
  (define-key first [prefix child] 'par-keymap-command)
  (define-key second [prefix other] 'par-keymap-other)
  (fset 'par-keymap-prefix-parent first)
  (let ((map (make-composed-keymap (list 'par-keymap-prefix-parent second))))
    (prin1 (list (where-is-internal 'par-keymap-command (list map))
                 (where-is-internal 'par-keymap-other (list map))
                 (lookup-key map [prefix missing])))
    (terpri)))
