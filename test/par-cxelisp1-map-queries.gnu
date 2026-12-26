keys-nil nil
keys-empty-list nil
keys-alist (a b)
keys-plist (:a :b)
keys-vector (0 1 2)
keys-empty-vector nil
keys-dup (a a)
keys-nil-value (a b)
keys-bad (error cl-no-applicable-method 42)
values-nil nil
values-alist (1 2)
values-plist (1 2)
values-vector (x y z)
values-empty-vector nil
values-dup (1 2)
values-nil (nil 2)
values-bad (error cl-no-applicable-method 42)
pairs-nil nil
pairs-alist ((a . 1) (b . 2))
pairs-plist ((:a . 1) (:b . 2))
pairs-vector ((0 . x) (1 . y) (2 . z))
pairs-empty-vector nil
pairs-dup ((a . 1) (a . 2))
pairs-nil-value ((a) (b . 2))
pairs-bad (error cl-no-applicable-method 42)
nested-alist 7
nested-plist 7
nested-vector nil
nested-default missing
nested-empty-keys ((a . 1))
nested-missing nil
nested-nil-map missing
nested-mixed 4
nested-nonmap nil
nested-bad-keys (error wrong-type-argument (sequencep 12))
nested-bad-default nil
