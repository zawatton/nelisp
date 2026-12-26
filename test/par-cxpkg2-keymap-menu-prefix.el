;; -*- lexical-binding: t; -*-
(let ((map (make-sparse-keymap)) (submap (make-sparse-keymap)))
  (define-key map (vector (make-symbol "group")) `(menu-item "group" ,submap))
  (let ((found (lookup-key map (vector (make-symbol "group")))))
    (prin1 (keymapp found))
    (terpri)))
