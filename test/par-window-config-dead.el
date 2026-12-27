;;; -*- lexical-binding: t -*-
;; set-window-configuration replaces a buffer killed since the snapshot.
(let ((a (get-buffer-create "a1")))
  (switch-to-buffer a)
  (let ((conf (current-window-configuration)))
    (switch-to-buffer "*scratch*")
    (kill-buffer a)
    (set-window-configuration conf)
    (prin1 (mapcar (function buffer-live-p) (list (window-buffer) (current-buffer))))) (terpri))
