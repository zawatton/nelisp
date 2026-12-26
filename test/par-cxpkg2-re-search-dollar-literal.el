;; -*- lexical-binding: t; -*-\n
(with-temp-buffer
  (insert "$0")
  (goto-char (point-min))
  (let ((position (re-search-forward "$\\([0-9]+\\)" nil t)))
    (prin1 (and position (list position (match-string 1)))))
  (terpri))
