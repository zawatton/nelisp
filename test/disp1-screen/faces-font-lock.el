;;; faces-font-lock.el --- screen scenario -*- lexical-binding: t; -*-
(s-buffer ";;; demo.el --- a comment\n"
          "(require 'subr-x)\n"
          "(defvar demo-var \"a string\" \"Doc with `quoted' symbol.\")\n"
          "(defun demo-fn (&optional arg)\n  \"Docstring.\"\n"
          "  (let ((x :key)) ; trailing\n    (when arg (error \"Bad %s\" x))))\n")
(emacs-lisp-mode)
(font-lock-mode 1)
(font-lock-ensure)
