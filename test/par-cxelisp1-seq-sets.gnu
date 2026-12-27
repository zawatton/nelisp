(seq-set-equal-p '(a b) '(b a)) => t
(seq-set-equal-p '(a a) '(a)) => t
(seq-set-equal-p '(1 2) [2 1]) => t
(seq-set-equal-p nil []) => t
(seq-set-equal-p "ab" "ba") => t
(seq-uniq '(a b a c b)) => (a b c)
(seq-uniq [a b a]) => (a b)
(seq-uniq "abaca") => (97 98 99)
(seq-uniq '((x 1) (x 1) (y 2))) => ((x 1) (y 2))
(seq-uniq '(1 2 1) (lambda (a b) (= (% a 2) (% b 2)))) => (1 2)
