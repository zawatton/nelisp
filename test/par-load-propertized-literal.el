;;; -*- lexical-binding: t -*-
(defun f () #("abc" 0 3 (x 1)))
(setq zz #("de" 0 1 (a t)))
(prin1 (list (f) zz (quote (#("g" 0 1 (b 2))))))
(terpri)
