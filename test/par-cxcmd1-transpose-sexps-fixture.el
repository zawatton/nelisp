;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(a) (b)")
  (goto-char 4)
  (set-mark 8)
  (setq mark-active t)
  (call-interactively 'transpose-sexps)
  (princ (format "text=%S point=%S mark=%S\n"
                 (buffer-string) (point) (mark t))))
