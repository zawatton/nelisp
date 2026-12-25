(repeat 5 (5 "abcdefghij
klmnop
"))
(other-buffer (3 5) (5 "abcdefghij
klmnop
"))
(type-after (9 "abcdxyzzefghij
klmnop
") (9 "abcdxyzzefghij
klmnop
"))
(edit-after (2 "QcRdefghij
klmnop
") (2 "QcRdefghij
klmnop
"))
(erase-after (1 "ew") (1 "ew"))
(changed-inside (3 "abhij
klmnop
") (3 "abhij
klmnop
"))
(undo-inside (3 "abhij
klmnop
") (3 "abhij
klmnop
"))
(undo-after (1 "aij
klmnop
") (1 "aij
klmnop
"))
(narrow (8 "abcdefghij
klmnop
") (8 "abcdefghij
klmnop
"))
(kill-buffer-inside "*Messages*" dead)
(after-kill (5 "abcdefghij
klmnop
") (5 "abcdefghij
klmnop
"))
(kill-after 3 dead)
(multibyte-switch (5 "abcdefghij
klmnop
") (5 "abcdefghij
klmnop
"))
(markers (9 7) (7 "aMMbcdefghij
klmnop
"))
(gc-between 5 (5 "abcdefghij
klmnop
"))
(nested (5 "abcdefgh1ij
klmnop
") (5 "abcdefgh1ij
klmnop
"))
(signal 5 (5 "abcdefghij
klmnop
"))
(many (5 "abcd----------efghij
klmnop
") (5 "abcd----------efghij
klmnop
"))
