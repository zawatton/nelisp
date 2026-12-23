(one 1 2 "ab	c
" (0 1 0 1))
(two 2 3 "ab	c
" (0 1 0 1))
(long 8 4 "ab	c
" (0 1 0 1))
(tab 8 3 "a	b
" (0 1 0 1))
(force-tab 2 3 "a       b
" (0 1 0 1))
(newline 1 2 "a
b" (0 1 0 1))
(end 1 2 "a" (0 1 0 1))
(force-end 2 3 "a " (0 1 0 1))
(multibyte 3 3 "a漢z" (0 1 0 1))
(zero 0 1 "abc
" (0 1 0 1))
(invalid (wrong-type-argument wholenump wrong) 1 "abc
" (0 1 0 1))
(narrowed 4 4 "a	b
" (0 1 0 1))
(display-table 2 2 "ab
" (0 1 0 1))
((advice 2) 3)
((redefined 2) 3)
