;;; split-size.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 60))
(split-window-below 5)
(split-window-right -20)
(setq window-min-height 2)
(enlarge-window 3)
(message "%S" (list (mapcar #'window-total-height (window-list)) (mapcar #'window-total-width (window-list))
                    (condition-case e (split-window-below 1) (error e)) (window-start) (window-end nil t)))
