integer (integer 2 nil)
integer-arg (integer 2 x)
string (string "ab" nil)
string-arg (string "ab" x)
eql (five 5 nil)
fallback (fallback nil nil)
large-int (integer 100000000000000000000 nil)
float (fallback 2.5 nil)
wrong-arity (error wrong-number-of-arguments)
extra-arity (error wrong-number-of-arguments)
around 8
around-next fallback
method-next-p base
method-next-p-fallback base
before-after (4 (before primary after))
no-method (error cl-no-applicable-method)
no-method-number 3
multi-dispatch (2 "x")
multi-dispatch-reverse (2 "x")
multi-no-method (error cl-no-applicable-method)
