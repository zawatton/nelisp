;;; winpos.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 20) (mapconcat #'identity (make-list 20 (concat (make-string 200 ?k) "\n")) ""))
(forward-line 22)
(redisplay)
(let ((a (window-start)) (b (window-end nil t)))
  (message "%S" (list a b (pos-visible-in-window-p) (pos-visible-in-window-p (point-max))
                      (pos-visible-in-window-p 1 nil t) (line-number-at-pos)
                      (progn (vertical-motion 1) (point)) (progn (vertical-motion -2) (point))
                      (current-column) (count-screen-lines a b))))
