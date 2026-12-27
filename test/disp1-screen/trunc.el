;;; trunc.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer "a\tb\tc\n" (make-string 100 ?x) "\n" (make-string 45 ?あ) "\n" (make-string 79 ?z) "\n" (make-string 80 ?z) "\nlast\n")
(setq truncate-lines t)
