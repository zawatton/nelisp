;;; par-frame-private-parameters.el --- Internal and tab entries -*- lexical-binding: t; -*-
;; GNU frames have none of these parameters before the tab bar is used.
(let ((frame (selected-frame)))
  (dolist (key '(tabs char-width char-height pixel-width pixel-height
                 pixel-extra-width pixel-provider menu-bar-pixel-height
                 display-color-cells display-depth))
    (prin1 (list key (and (frame-parameter frame key) t)
                 (and (assq key (frame-parameters frame)) t)
                 (and (frame-parameter nil key) t)))
    (terpri)))
