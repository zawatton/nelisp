;;; scroll-jump.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 100))
(redisplay)
(forward-line 30)
(redisplay)
(message "%S" (list (window-start) (window-end nil t) (count-lines 1 (window-start))))
