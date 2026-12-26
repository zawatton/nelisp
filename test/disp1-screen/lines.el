;;; lines.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer (s-lines 8) (make-string 100 ?w) "\n")
(setq line-prefix "> " wrap-prefix "++ " header-line-format '(" HEAD %b " (:eval (format "%d" (+ 1 2))))
      tab-line-format '("TAB-LINE %l"))
