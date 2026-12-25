;;; par-bufloc-window-live.el --- Live window parity -*- lexical-binding: t; -*-
(save-window-excursion
  (let* ((live (selected-window))
         (sibling (split-window live))
         (parent (window-parent live)))
    (prin1 (list 'live (window-live-p live) (window-live-p sibling)
                 (windowp parent) (window-live-p parent)
                 (window-live-p nil) (window-live-p (vector 'emacs-window))))
    (terpri)
    (delete-window sibling)
    (prin1 (list 'deleted (window-live-p sibling)
                 (window-live-p live)))
    (terpri)))
