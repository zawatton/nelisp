elt-alist 1
elt-alist-default missing
elt-alist-nil nil
elt-plist 2
elt-plist-missing missing
elt-vector y
elt-vector-missing missing
elt-empty missing
elt-equal 7
elt-bad (error cl-no-applicable-method a)
delete-alist (((b . 2)) ((a . 1) (b . 2)))
delete-alist-last (nil ((a . 1)))
delete-missing (((a . 1)) ((a . 1)))
delete-plist ((:b 2) (:a 1 :b 2))
delete-vector ([a nil c] [a nil c])
delete-vector-missing ([a b] [a b])
delete-nil nil
delete-bad (error cl-no-applicable-method a)
delete-bad-key [a]
delete-plist-missing ((:a 1) (:a 1))
copy-nil (t nil nil)
copy-alist (nil ((a . 1) (b . 2)) ((a . 1) (b . 2)))
copy-plist (nil (:a 1 :b 2) (:a 1 :b 2))
copy-vector (nil [a b] [a b])
copy-string (nil "abc" "abc")
copy-empty-list (t nil nil)
copy-tail (nil ((a . 1)) ((a . 1)))
copy-bad (error cl-no-applicable-method 42)
copy-string-uni (nil "abc" "abc")
copy-plist-empty nil
length-nil 0
length-alist 2
length-plist 2
length-vector 3
length-empty-vector 0
length-empty-plist 0
length-string 3
length-bad (error cl-no-applicable-method 42)
length-odd-plist 1
length-duplicates 2
contains-alist-hit t
contains-alist-miss nil
contains-plist-hit (:a 1)
contains-plist-miss nil
contains-vector-hit t
contains-vector-miss nil
contains-vector-neg nil
contains-nil nil
contains-bad (error cl-no-applicable-method 42)
contains-equal t
