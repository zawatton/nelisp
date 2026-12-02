;;; par-keymap-remap-default-reverse.el --- Reverse traversal of remaps and defaults -*- lexical-binding: t; -*-

(let ((parent (make-sparse-keymap)))
  (define-key parent [t] 'par-keymap-original)
  (define-key parent [remap par-keymap-original] 'par-keymap-replacement)
  (fset 'par-keymap-remap-parent parent)
  (let* ((map (cons 'keymap 'par-keymap-remap-parent))
         (maps (list map)))
    (prin1 (list (where-is-internal 'par-keymap-replacement maps)
                 (where-is-internal 'par-keymap-replacement maps nil nil t)
                 (lookup-key map [unbound] t)
                 (lookup-key map [unbound])))
    (terpri)))
