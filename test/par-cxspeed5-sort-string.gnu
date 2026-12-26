ascii ("" "a" "aa" "b")
ascii-vector ["" "a" "aa" "b"]
unicode ("a" "e" "é" "日本")
unicode-vector ["a" "e" "é" "日本"]
raw-byte ("\\301" "\\377" "é" "日本")
raw-byte-vector ["\\301" "\\377" "é" "日本"]
nul ("" "a" "a\\0b" "ab")
nul-vector ["" "a" "a\\0b" "ab"]
wrong-type (wrong-type-argument (stringp 1))
wrong-type-vector (wrong-type-argument (stringp 1))
value-less ("\\301" "\\377" "é" "日本")
