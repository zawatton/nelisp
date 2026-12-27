(seq-contains-p '(a b c) 'b) => t
(seq-contains-p [a b c] 'z) => nil
(seq-contains-p "abc" 98) => t
(seq-contains-p '(1 2 3) 2 #'=) => t
(seq-set-equal-p '(a a b) '(b a)) => t
(seq-position '(a b a) 'a) => 0
(seq-position [a b c] 'z) => nil
(seq-position "λaλ" 97) => 1
(seq-positions '(a b a c) 'a) => (0 2)
(seq-positions [1 2 1] 1) => (0 2)
(seq-positions '(1 2 3 4) 0 (lambda (x y) (= (% x 2) y))) => (1 3)
(seq-position 42 'x) => (error (wrong-type-argument sequencep 42))
