delete-and-extract-region (2 -1) (2 -1)
delete-and-extract-region (-1 2) (-1 2)
delete-and-extract-region (1 9) (1 9)
delete-and-extract-region (9 1) (9 1)
kill-region (2 -1) (2 -1)
kill-region (-1 2) (-1 2)
kill-region (1 9) (1 9)
kill-region (9 1) (9 1)
buffer-substring (2 -1) (2 -1)
buffer-substring (-1 2) (-1 2)
buffer-substring (1 9) (1 9)
buffer-substring (9 1) (9 1)
(args-out-of-range 2 -1) (2 "abc") nil
(args-out-of-range 2 7) (2 "abc") nil
nil (1 "bc") "a"
nil (1 "bc") ""
(wrong-type-argument 1.5) (1 "bc") ""
(wrong-type-argument a) (1 "bc") ""
(args-out-of-range 1 -2) (1 "bc") ""
(args-out-of-range 4) (1 "bc") ""
nil (1 "c") "b"
