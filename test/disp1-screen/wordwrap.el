;;; wordwrap.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (mapconcat #'identity (make-list 5 "alpha beta gamma delta epsilon zeta eta theta iota kappa lambda mu nu xi omicron pi") " ") "\n\tindented " (make-string 90 ?q) " end\n")
(setq word-wrap t wrap-prefix "  .. ")
