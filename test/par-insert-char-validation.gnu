(bad-character (insert-char -1 0)) (ERR wrong-type-argument characterp -1)
(bad-count (insert-char 97 1.5)) (ERR wrong-type-argument fixnump 1.5)
(bad-count-string (insert-char 97 "2")) (ERR wrong-type-argument fixnump "2")
(negative-count (insert-char 97 -2)) nil
