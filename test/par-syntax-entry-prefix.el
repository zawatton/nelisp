;;; par-syntax-entry-prefix.el --- Lisp motion over an expression prefix -*- lexical-binding: t; -*-

(let ((fixture (expand-file-name "../vendor/emacs-lisp/subr.el"
                                 (file-name-directory load-file-name))))
  (with-temp-buffer
    (insert-file-contents fixture)
    (emacs-lisp-mode)
    (goto-char 7581)
    (let ((prefix (char-before)))
      (backward-prefix-chars)
      (prin1 (list 'backward-prefix 7581 prefix (point)))
      (terpri))))
