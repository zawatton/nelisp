(1 (one 1 two "2"))
(2 nil (x 1 y 2))
(ERR wrong-type-argument (symbolp 3))
(ERR wrong-type-argument (symbolp "s"))
(foo foo nil t nil)
(3 ("a" "b" "c"))
(t nil nil)
(nil t)
(nil "car" nil nil)
(nil t ## :k t)
(a\ b \1 \#x \1.5 a\(b \?x \'q)
("a\"b\\c" "line
feed" "tab	x" "" "é λ 漢" "��A")
(97 10 40 32 955)
"\"a\\nb\\fc\""
"\"\\1\\11\\12\\177\""
"\"\\310\\311\""
"\"\\x03bb\\ a\""
"'#'`(a ,b ,@c)"
("(1 2 3 ...)" "[1 2 3 ...]")
"(1 (2 ...))"
"#1=(1 2 . #1#)"
"#1=[1 #1#]"
"(#1=(#2=\"x\") #1# #2#)"
"(g g)"
"(#:g #:g)"
"(#1=(a) #1# . #2=[#2# #s(hash-table test equal data (k #1#))])"
"#s(hash-table test equal data (\"k\" 1))"
(1.0 -0.0 1e+100 1.5e-07 0.1 0.3333333333333333 1.0e+INF -1.0e+INF 123456789012345678901234567890)
"\"a b\"|a b|   ab|ab   |00042|ff|FF|10|λ|1.234568e+04|1e-10|0.6666666667"
((a . b) . 9)
31
(ERR invalid-read-syntax ("expected )"))
(ERR invalid-read-syntax (")"))
(ERR end-of-file nil)
(ERR end-of-file nil)
