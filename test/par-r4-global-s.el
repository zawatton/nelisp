;;; par-r4-global-s.el --- User defvar after runtime initialization -*- lexical-binding: t; -*-

(dolist (name '(s sym needed output))
  (prin1 (list 'initially-bound name (boundp name)))
  (terpri))

(defvar s 'par-r4-initial-value)
(prin1 (list 'after-defvar (symbol-value 's)))
(terpri)
