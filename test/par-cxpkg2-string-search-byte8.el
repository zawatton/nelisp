;; -*- lexical-binding: t; -*-
(prin1 (list (string-search "\377" "a\377ø") (string-search (make-string 1 255) "a\377a")))
(terpri)
