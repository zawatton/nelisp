;;; scroll.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 100))
(setq scroll-margin 3 scroll-conservatively 101)
(forward-line 50)
(redisplay)
(forward-line -12)
(redisplay)
(message "%S" (list (window-start) (window-end nil t) (count-lines 1 (window-start)) (pos-visible-in-window-p) (vertical-motion 0)))
