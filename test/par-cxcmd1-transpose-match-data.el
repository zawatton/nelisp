;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "alpha beta")
  (goto-char 1)
  (set-match-data nil)
  (let ((current-prefix-arg nil) (prefix-arg nil))
    (call-interactively 'transpose-words))
  (princ (format "transpose-words|%S|%S|%S
"
                 (buffer-string) (point) (match-data t))))
