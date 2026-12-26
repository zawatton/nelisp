(with-temp-buffer
  (insert "a b a")
  (goto-char (point-max))
  (let ((negative (list (search-forward "a" nil nil -1) (point))))
    (goto-char (point-min))
    (prin1 (list negative (search-forward "a" nil nil 0) (point)))
    (terpri)))
(with-temp-buffer
  (insert "a b a")
  (goto-char (point-max))
  (prin1 (list (search-backward "a" nil t -1) (point)))
  (terpri))
