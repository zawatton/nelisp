("" (ok ""))
(" " (ok ""))
("  a  b  " (ok "a b"))
("	a	b	" (ok "a b"))
("a
b" (ok "a b"))
("
 a 
" (ok "a"))
(" a	
b 	 c " (ok "a b c"))
("λ  x
y" (ok "λ x y"))
("a b" (ok "a b"))
((unibyte-string 32 97 9 98 32) (ok "a b"))
(17 (error wrong-type-argument (sequencep 17)))
(nil (error wrong-type-argument (arrayp nil)))
