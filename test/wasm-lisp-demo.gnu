5
A-100  apple       120 x     0.35     0 sold  fruit,fresh
B-200  bread        15 x     2.80     0 sold  fresh,bakery
C-300  coffee        8 x    12.50     0 sold  dry
D-400  dates        40 x     4.10     0 sold  fruit,dry
E-500  eggs         30 x     3.20     0 sold  fresh
stock value: 444.00
"stock value: 444.00
"
(("A-100" "B-200" "E-500") ("A-100" "D-400") nil)
(ok 980)
  say: 5
(ok 1250 3750)
(short "C-300" 9 5)
(ok 13)
(failed shop-no-such-item "Z-999")
(failed shop-bad-script "unknown word" "grind")
(failed shop-bad-script "stack underflow" "+")
(failed arithmetic)
(ok stopped 1764)
(ok 42 42)
(ok)
((ok 2583) "9.45")
0
("Ann: 4 sales, 26.85" "Bob: 1 sales, 25.00")
(error "Unknown command open")
A-100  apple        71 x     0.35    49 sold  fruit,fresh
B-200  bread        10 x     2.80     5 sold  fresh,bakery
C-300  coffee        3 x    12.50     5 sold  dry
D-400  dates        33 x     4.10     7 sold  fruit,dry
E-500  eggs         37 x     3.20     5 sold  fresh
stock value: 344.05
"stock value: 344.05
"
("apple" "dates" "bread")
459.0
"average 459.00, 3.440e+04"
(("A-100" . 86063906707749494207313633598256) ("B-200" . 86502259165117102687477635298402) ("C-300" . 86940611622484711167641636998548) ("D-400" . 87378964079852319647805638698694) ("E-500" . 87817316537219928127969640398840))
434703058112423555838208184992740
((add . 6) (rollback . 5) (sell . 12))
((rollback "'B-200 1 sell 'C-300 9 sell") (rollback "'Z-999 price") (rollback "'A-100 1 sell grind") (rollback "1 +") (rollback "1 0 /"))
(shop-out-of-stock "A-100" 100000 71)
(shop-no-such-item "Q-000")
