;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "!")
  (goto-char (point-min))
  (set-mark (point-max))
  (setq mark-active t)
  (set-match-data nil)
  (let ((err nil))
    (condition-case e
        (call-interactively 'base64-decode-region)
      (error (setq err (error-message-string e))))
    (princ (format "text=%S point=%S mark=%S error=%S
"
                   (buffer-string) (point) (mark t) err))))
