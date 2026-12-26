;;; -*- lexical-binding: t; -*-
(setq warning-suppress-types '((obsolete)))
(setq inhibit-message t)
(let ((inhibit-message t)
      (warning-suppress-types '((obsolete))))
  (require 'cl))
(unless (macrop 'loop)
  (load (expand-file-name "../packages/emacs-lib-core/src/emacs-loop-compat.el"
                          (file-name-directory (or load-file-name buffer-file-name)))))
(prin1 (loop for item in '(a b c) when (not (eq item 'b)) collect item))
(terpri)
