;;; -*- lexical-binding: t -*-
(with-temp-buffer
  (insert "bar")
  (goto-char (point-min))
  (let ((m1 (copy-marker (point) nil)) (m2 (copy-marker (point) t)))
    (prin1 (list m1 m2))
    (looking-at "\\(\\)")
    (prin1 (list m1 m2))
    (replace-match "foo")
    (prin1 (list m1 m2 (buffer-string))))
)
(terpri)
