;;; -*- lexical-binding: t; -*-
(when (null (string-match "${\\([^}]+\\)}" "before ${x}"))
  (load (expand-file-name "../lisp/nelisp-stdlib-regexp.el"
                          (file-name-directory load-file-name)) nil t)
  (unless (equal (string-match "${\\([^}]+\\)}" "before ${x}") 7)
    (fset 'string-match (symbol-function 'nlre--string-match-entry))))
(let ((position (string-match "${\\([^}]+\\)}" "before ${x}")))
  (prin1 (list position (match-string 1 "before ${x}"))))
(terpri)
