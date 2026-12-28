;; -*- lexical-binding: t; -*-
(prin1 (list (characterp ?A) (characterp #x10ffff)
             (characterp -1) (characterp #x110000) (characterp "A")))
(terpri)
