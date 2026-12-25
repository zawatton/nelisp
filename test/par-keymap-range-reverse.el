;;; par-keymap-range-reverse.el --- Live char-table ranges in reverse traversal -*- lexical-binding: t; -*-

(let ((map (current-global-map)))
  (define-key map [(300 . 303)] 'par-keymap-old-range)
  (let* ((maps (list map))
         (old (where-is-internal 'par-keymap-old-range maps)))
    (set-char-table-range (cadr map) '(300 . 303) 'par-keymap-new-range)
    (prin1 (list old
                 (where-is-internal 'par-keymap-new-range maps)
                 (where-is-internal 'par-keymap-old-range maps)))
    (terpri)))
