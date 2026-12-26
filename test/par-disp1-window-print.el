;;; par-disp1-window-print.el --- printed windows -*- lexical-binding: t; -*-
(let ((w (selected-window)) (n (split-window-below)))
  (princ (format "%S %s %S\n" w n (list w n)))
  (delete-window n) (prin1 n) (terpri))
