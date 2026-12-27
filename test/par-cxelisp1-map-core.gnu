alist-get 1
alist-miss fallback
plist-get 2
hash-get 3
array-get y
alist-keys (a b)
array-keys (0 1 2)
plist-values (1 2)
array-values (x y z)
alist-delete ((b . 2))
plist-delete (:b 2)
nested (error wrong-type-argument (listp 4))
