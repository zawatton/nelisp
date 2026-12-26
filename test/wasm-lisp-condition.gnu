1
5
42
1
2
(no-catch nil 3)
(no-catch nowhere 7)
(no-catch b 7)
(no-catch x 2)
wta
(wrong-type-argument listp 1)
([1] 3)
arith-error
yes
(arith-error)
3
(ok 3)
(3 (caught my-child (-3)))
(my-child -1)
(my-error 1 2)
(quit)
(error "boom")
(error "plain failure")
(outer (wrong-type-argument listp 1))
(my-error (wrong-type-argument listp 1))
(void-function frobnicate)
(void-variable nowhere-bound)
nil
2
(body (body cleanup))
(1 (a b))
(e (c))
(inner outer)
2
(0 0)
9
0
100
(-3)
two
(wrong-type-argument listp sym)
(wrong-type-argument symbolp 1)
