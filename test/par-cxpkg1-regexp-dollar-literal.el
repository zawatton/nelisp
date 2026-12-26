;;; -*- lexical-binding: t; -*-
(let ((text "x is ${x}"))
  (string-match "${\\([^}]+\\)}" text)
  (prin1 (list (match-string 0 text) (match-string 1 text))))
(terpri)
(prin1 (list (string-match "a$b" "a$b")
             (string-match "foo$" "foo")))
(terpri)
