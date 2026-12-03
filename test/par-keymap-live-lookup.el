;;; par-keymap-live-lookup.el --- Menu filters can edit the lookup vector -*- lexical-binding: t; -*-

(let* ((map (make-sparse-keymap))
       (child (make-sparse-keymap))
       (keys (vector 'prefix 'old)))
  (define-key child [old] 'old-command)
  (define-key child [new] 'new-command)
  (define-key map [prefix]
    (list 'menu-item "Prefix" child :filter
          (lambda (binding)
            (aset keys 1 'new)
            binding)))
  (prin1 (list (lookup-key map keys)
               (lookup-key map [prefix old])
               (lookup-key map [prefix missing])
               (lookup-key map [prefix old extra])))
  (terpri))
