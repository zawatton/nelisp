("" 5 (ok ""))
("one two three" 5 (ok "one
two
three"))
("one two three" 8 (ok "one two
three"))
("supercalifragilistic" 4 (ok "supercalifragilistic"))
("one
two three" 6 (ok "one
two
three"))
("  one two  three " 7 (ok "  one
two
three"))
("a	b c" 3 (ok "a b
c"))
("λambda λeta" 6 (ok "λambda
λeta"))
((unibyte-string 97 32 98 32 99) 2 (ok "a
b
c"))
("word,punct; and more" 8 (ok "word,punct;
and more"))
("one two" 0 (ok "one
two"))
(17 5 (ok ""))
