;;; -*- lexical-binding: t; -*-
(let ((table (default-value (quote emacs-lisp-mode-syntax-table))))
  (with-temp-buffer
    (set-syntax-table table)
    (prin1 (mapcar (lambda (character) (char-syntax character))
                   (number-sequence 0 255)))
    (terpri)))
