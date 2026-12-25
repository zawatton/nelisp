(1 200 300 400 500 600)
(err error (4))
4
quit
((2 3) (3 4) (4 5) (5 6) (6 7) (7 8))
200
(1 2 9)
((1 nil) (2 nil) (3 nil) (4 nil) (5 nil) (6 nil))
((1 nil) (2 nil) (3 nil) (4 nil) (5 nil) (6 nil))
(1 2 3 4 5 6)
(err wrong-number-of-arguments ((0 . 0) 1))
(err wrong-number-of-arguments ((2 . 2) 1))
(err error (3 2))
out
(6 5 4 3 2 1)
(err wrong-number-of-arguments ((1 . 1) 2))
(2000 7 nil d)
(err wrong-type-argument (hash-table-p x))
(err wrong-type-argument (hash-table-p [1]))
(err wrong-type-argument (hash-table-p nil))
(err wrong-number-of-arguments (#<subr gethash> 4))
(err wrong-number-of-arguments (#<subr puthash> 2))
(1 1 5)
1
(adv 2)
7
(err void-variable (h))
(mapc nil done)
(((1) ((t mapc 2) (t cb-walk 2))) ((2) ((t mapc 2) (t cb-walk 2))))
(err error (1))
(((1) ((t mapc 2) (t cb-walk 2))))
(mapc thr (1))
(((1) ((t mapc 2) (t cb-walk 2))))
(maphash nil done)
(((1 2) ((t maphash 2) (t cb-walk 2))) ((3 4) ((t maphash 2) (t cb-walk 2))))
(err error (1 2))
(((1 2) ((t maphash 2) (t cb-walk 2))))
(maphash thr (1 2))
(((1 2) ((t maphash 2) (t cb-walk 2))))
(sort nil done)
(((1 2) ((t sort 2) (t cb-walk 2))) ((3 1) ((t sort 2) (t cb-walk 2))))
(err error (1 2))
(((1 2) ((t sort 2) (t cb-walk 2))))
(sort thr (1 2))
(((1 2) ((t sort 2) (t cb-walk 2))))
((1 2 3 4 5 6) (1 2 3 4 5 6))
t
nil
[1 2]
(err wrong-type-argument (listp 2))
(err circular-list ((1 2 1 2 . #2)))
4
(err error (4))
quit
(err wrong-number-of-arguments ((2 . 2) 1))
(short 2 (1 2))
(long 6 (1 2 3 4))
(err wrong-type-argument (listp 7))
(cut 1 (1 2 3 4))
(11 12 21 22 31 32)
5000
3100000
(((t mapc 2 (1 2))) ((t mapc 2 (1 2))))
((1) (2) (3) (4) (5) (6))
((1) (exit))
(advised (before 1 2))
((1 2) (1 2))
(1 4 9 16 25 36)
(1)
(err wrong-type-argument (listp 2))
(err circular-list ((1 2 1 2 . #2)))
4
(err error (4))
(short (1 2))
(long (1 2 3 4 5 6 7 8 9))
(atom (1 2))
(cut (1 2 3 4 5 6))
((11 12) (21 22) (31 32))
200010000
50
(((t mapcar 2 (1 2))) ((t mapcar 2 (1 2))))
(advised 1 2)
(2 3 4 5 6)
15
(((t mapcar 2 (1 2 3 4 5))) ((t mapcar 2 (1 2 3 4 5))) ((t mapcar 2 (1 2 3 4 5))) ((t mapcar 2 (1 2 3 4 5))) ((t mapcar 2 (1 2 3 4 5))))
(err error (4))
4
((1 2 3 4 5) (exit exit exit))
end
