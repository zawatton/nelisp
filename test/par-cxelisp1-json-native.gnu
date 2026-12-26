scalars (:null t :false 42 "λ")
defaults #s(hash-table test equal data ("a" [1 2] "b" :null))
hash object (t 1)
array list (1 2)
null false [nil no]
duplicate keys #s(hash-table test equal data ("a" 2))
whitespace [1]
empty (error json-end-of-file (1 nil 0))
truncated (error json-end-of-file (1 nil 2))
invalid utf8 (error json-utf8-decode-error (1 nil 3))
