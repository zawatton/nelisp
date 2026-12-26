;;; faces-region.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 6))
(forward-line 1)
(forward-char 3)
(transient-mark-mode 1)
(push-mark (point) t t)
(forward-line 2)
(forward-char 4)
