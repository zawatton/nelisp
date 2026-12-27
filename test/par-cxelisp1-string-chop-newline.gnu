("" (ok ""))
("abc" (ok "abc"))
("abc
" (ok "abc"))
("
" (ok ""))
("

" (ok "
"))
("abc
" (ok "abc"))
("λ
" (ok "λ"))
("λ" (ok "λ"))
("a
b
" (ok "a
b"))
((unibyte-string 97 10) (ok "a"))
(17 (error wrong-type-argument (sequencep 17)))
(nil (ok nil))
