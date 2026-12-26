;; -*- lexical-binding: t; -*-
(defun cxcmd1-conf-space-keywords (regexp)
  (interactive (list "a"))
  (conf-space-keywords regexp))
(with-temp-buffer
  (insert "alpha beta\ngamma delta\n")
  (text-mode)
  (call-interactively 'cxcmd1-conf-space-keywords)
  (princ (format "mode=%S text=%S\n" major-mode (buffer-string))))
