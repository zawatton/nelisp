;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "a^b")
  (goto-char (point-min))
  (prin1 (looking-at-p "a^b")))
(terpri)
