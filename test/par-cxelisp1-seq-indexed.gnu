doseq-expansion (seq-do #'(lambda (x) (message "%s" x)) [1 2])
doseq-list (a b c)
doseq-string (97 98 99)
doseq-vector (4 5)
do-indexed ((a 0) (b 1) (c 2))
do-indexed-empty nil
map-indexed-list ((a 0) (b 1) (c 2))
map-indexed-string ((97 . 0) (98 . 1))
map-indexed-vector (2 5)
map-indexed-empty nil
sort-by-list (error wrong-type-argument (sequencep b))
sort-by-vector [(1 . "a") (2 . "b")]
