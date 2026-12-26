(require (quote json))
(with-temp-buffer
  (insert "ab")
  (goto-char 2)
  (json-insert (quote ((name . "x") (ok . t))))
  (prin1 (list (buffer-string) (point)))
  (terpri))
