;; -*- lexical-binding: t; -*-
(let ((original (symbol-function 'word-search-forward)))
  (defalias 'word-search-forward
    (lambda (text)
      (interactive (list "alpha"))
      (funcall original text)))
  (with-temp-buffer
    (insert "alpha beta")
    (goto-char (point-min))
    (call-interactively 'word-search-forward)
    (princ (format "point=%S match=%S\n" (point) (match-data t)))))
