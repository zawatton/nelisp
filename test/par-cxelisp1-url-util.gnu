hexify "a%20b%2F%CE%BB"
hexify-empty ""
unhex "a b"
unhex-plus "a+b"
unhex-invalid "%Q1"
parse-query (("c" "") ("b" "two+words") ("a" "1"))
parse-empty (("" ""))
build-query (error wrong-type-argument (listp "1"))
normalize "http://example.com/a/../b"
domain (error wrong-type-argument (url "https://user@example.com:8080/a"))
filename "b.txt"
extension ".txt"
nil ""
wrong (error wrong-type-argument (stringp 42))
