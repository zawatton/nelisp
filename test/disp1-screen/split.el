;;; split.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 60))
(split-window-below)
(split-window-right)
(other-window 2)
(switch-to-buffer (get-buffer-create "second"))
(insert (s-lines 40))
(goto-char (point-min))
(message "heights %S widths %S" (mapcar #'window-total-height (window-list)) (mapcar #'window-total-width (window-list)))
