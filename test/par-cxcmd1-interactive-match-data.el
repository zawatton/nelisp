;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "alpha beta")
  (goto-char 6)
  (set-match-data nil)
  (let ((current-prefix-arg nil) (prefix-arg nil))
    (call-interactively 'delete-char))
  (princ (format "delete-char|%S|%S|%S
"
                 (buffer-string) (point) (match-data t))))
(with-temp-buffer
  (insert "alpha beta")
  (goto-char 7)
  (set-match-data nil)
  (let ((current-prefix-arg nil) (prefix-arg nil))
    (call-interactively 'delete-backward-char))
  (princ (format "delete-backward-char|%S|%S|%S
"
                 (buffer-string) (point) (match-data t))))
