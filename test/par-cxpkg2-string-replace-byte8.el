;; -*- lexical-binding: t; -*-
(prin1 (string-replace "\\377" "x" "a\\377ø"))
(terpri)
