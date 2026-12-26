;;; par-define-key-event-list.el --- event lists as keys -*- lexical-binding: t; -*-

(dolist (key (list [(97)] (vector (list ?b)) [(control 99)] [(meta shift 100)]
                   [(tab)] [(97 . nil) 98] [(97 . x)] [(mouse-2)]))
  (let ((map (make-sparse-keymap)))
    (prin1 (condition-case err
               (progn (define-key map key 'ignore) map)
             (error err)))
    (terpri)))
(prin1 (progn (require 'reftex-sel) (lookup-key reftex-select-label-mode-map "b")))
(terpri)
(prin1 (functionp (lookup-key reftex-select-label-mode-map "a")))
(terpri)
