;;; faces-split.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 4))
(setq header-line-format "HEADER %b")
(split-window)
(split-window nil nil t)
(other-window 1)
