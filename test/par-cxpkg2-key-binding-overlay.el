;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "x")
  (let* ((map (make-sparse-keymap))
         (overlay (make-overlay (point-min) (point-max))))
    (define-key map [f20] 'par-overlay-command)
    (overlay-put overlay 'keymap map)
    (goto-char (point-min))
    (prin1 (key-binding [f20]))
    (terpri)))
