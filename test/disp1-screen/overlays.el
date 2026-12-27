;;; overlays.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 8))
(overlay-put (make-overlay 3 6) 'before-string "<B>")
(overlay-put (make-overlay 3 6) 'after-string "<A>")
(overlay-put (make-overlay 12 12) 'before-string (propertize "two\nrows" 'face 'bold))
(overlay-put (make-overlay 30 35) 'display "OVDISP")
(overlay-put (make-overlay 50 60) 'after-string (make-string 90 ?s))
(overlay-put (make-overlay (point-max) (point-max)) 'after-string "EOB-STRING\nsecond")
