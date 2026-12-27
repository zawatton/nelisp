;;; linenum.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 30) (make-string 100 ?w) "\n")
(display-line-numbers-mode 1)
(forward-line 3)
(hl-line-mode 1)
