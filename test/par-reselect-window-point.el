;;; par-reselect-window-point.el --- Reselecting a window keeps point -*- lexical-binding: t; -*-

;; `save-selected-window' run while another buffer is current must leave the
;; selected window's buffer point where it was.

(pop-to-buffer (get-buffer-create "*par-reselect*"))
(insert "abc")
(goto-char 1)
(select-window (selected-window))
(goto-char 4)
(with-current-buffer (get-buffer-create "*par-other*")
  (save-selected-window nil))
(prin1 (list (point) (window-point)))
(terpri)
(with-current-buffer "*par-other*"
  (select-window (selected-window)))
(prin1 (list (buffer-name) (point) (window-point)))
(terpri)
