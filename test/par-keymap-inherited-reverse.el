;;; par-keymap-inherited-reverse.el --- Inherited reverse bindings -*- lexical-binding: t; -*-

(let ((parent (make-sparse-keymap)))
  (define-key parent [inherited] 'par-keymap-command)
  (fset 'par-keymap-parent parent)
  (let ((map (cons 'keymap 'par-keymap-parent)) visited)
    (map-keymap (lambda (key _) (push key visited)) map)
    (prin1 (list visited
                 (where-is-internal 'par-keymap-command (list map))
                 (where-is-internal 'par-keymap-absent (list map))))
    (terpri)))
