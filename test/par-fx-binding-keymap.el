;;; par-fx-binding-keymap.el --- Reverse lookup through prefix maps -*- lexical-binding: t; -*-

(let ((map (make-sparse-keymap))
      (parent (make-sparse-keymap))
      (prefix (make-sparse-keymap)))
  (set-keymap-parent map parent)
  (define-key map [97] 'par-fx-binding-command)
  (define-key parent [98] 'par-fx-binding-command)
  (define-key map [112] prefix)
  (define-key prefix [99] 'par-fx-binding-command)
  (define-key map [100] 'par-fx-binding-other)
  (define-key parent [100] 'par-fx-binding-command)
  (prin1
   (list 'reverse-prefix
         (sort (mapcar #'key-description
                       (where-is-internal 'par-fx-binding-command (list map)))
               #'string<)))
  (terpri)
  (define-key prefix [99] 'par-fx-binding-other)
  (prin1
   (list 'reverse-after-change
         (sort (mapcar #'key-description
                       (where-is-internal 'par-fx-binding-command (list map)))
               #'string<)))
  (terpri))
