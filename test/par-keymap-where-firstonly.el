;;; par-keymap-where-firstonly.el --- FIRSTONLY, NOINDIRECT and reverse-cache lifetime -*- lexical-binding: t; -*-

(let* ((map (make-sparse-keymap))
       (maps (list map)))
  (define-key map [event] 'par-keymap-original)
  (let ((first (where-is-internal 'par-keymap-original maps t)))
    (setcdr (cadr map) 'par-keymap-new)
    (prin1 (list first
                 (where-is-internal 'par-keymap-new maps t)
                 (where-is-internal 'par-keymap-new maps t t)
                 (where-is-internal 'par-keymap-new maps t)))
    (terpri)))

(let ((map (make-sparse-keymap)))
  (put 'par-keymap-non-event 'non-key-event t)
  (define-key map [par-keymap-non-event] 'par-keymap-command)
  (prin1 (list (where-is-internal 'par-keymap-command (list map) 'non-ascii t)
               (where-is-internal 'par-keymap-command (list map) t t)))
  (terpri))
