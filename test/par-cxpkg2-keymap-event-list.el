;; -*- lexical-binding: t; -*-
(let ((map (make-sparse-keymap)))
  (define-key map (vector '(tab)) 'event-list-binding)
  (prin1 (lookup-key map [tab]))
  (terpri))
