parse ("" (ERR json-end-of-file (1 nil 0)) (ERR json-end-of-file (1 nil 0)) (ERR json-end-of-file (1 nil 0)))
parse (" " (ERR json-end-of-file (1 nil 1)) (ERR json-end-of-file (1 nil 1)) (ERR json-end-of-file (1 nil 1)))
parse ("1" 1 1 1)
parse ("-1.5e3" -1500.0 -1500.0 -1500.0)
parse ("01" (ERR json-trailing-content (1 nil 2)) (ERR json-trailing-content (1 nil 2)) (ERR json-trailing-content (1 nil 2)))
parse ("1." (ERR json-end-of-file (1 nil 2)) (ERR json-end-of-file (1 nil 2)) (ERR json-end-of-file (1 nil 2)))
parse (".5" (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)))
parse ("+1" (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)))
parse ("NaN" (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)))
parse ("Infinity" (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)) (ERR json-parse-error (1 nil 1)))
parse ("true" t t t)
parse ("false" :false :f :false)
parse ("null" :null nil :null)
parse ("nul" (ERR json-parse-error (1 nil 3)) (ERR json-parse-error (1 nil 3)) (ERR json-parse-error (1 nil 3)))
parse ("\"a\"" "a" "a" "a")
parse ("\"\\u00e9\\ud83d\\ude00\"" "Ã©ðŸ˜€" "Ã©ðŸ˜€" "Ã©ðŸ˜€")
parse ("\"\\ud800\"" (ERR json-invalid-surrogate-error (1 nil 8)) (ERR json-invalid-surrogate-error (1 nil 8)) (ERR json-invalid-surrogate-error (1 nil 8)))
parse ("\"\\x\"" (ERR json-escape-sequence-error (1 nil 3)) (ERR json-escape-sequence-error (1 nil 3)) (ERR json-escape-sequence-error (1 nil 3)))
parse ("\"a
b\"" (ERR json-parse-error (2 nil 3)) (ERR json-parse-error (2 nil 3)) (ERR json-parse-error (2 nil 3)))
parse ("\"a" (ERR json-end-of-file (1 nil 2)) (ERR json-end-of-file (1 nil 2)) (ERR json-end-of-file (1 nil 2)))
parse ("[1,2]" [1 2] (1 2) [1 2])
parse ("[1,]" (ERR json-parse-error (1 nil 4)) (ERR json-parse-error (1 nil 4)) (ERR json-parse-error (1 nil 4)))
parse ("[,1]" (ERR json-parse-error (1 nil 2)) (ERR json-parse-error (1 nil 2)) (ERR json-parse-error (1 nil 2)))
parse ("[]" [] nil [])
parse ("{}" #s(hash-table test equal) nil nil)
parse ("{\"a\":1,\"a\":2}" #s(hash-table test equal data ("a" 2)) ((a . 1) (a . 2)) (:a 1 :a 2))
parse ("{\"b\":[{\"c\":null}]}" #s(hash-table test equal data ("b" [#s(hash-table test equal data ("c" :null))])) ((b ((c)))) (:b [(:c :null)]))
parse ("{a:1}" (ERR json-parse-error (1 nil 2)) (ERR json-parse-error (1 nil 2)) (ERR json-parse-error (1 nil 2)))
parse ("{\"a\" 1}" (ERR json-parse-error (1 nil 6)) (ERR json-parse-error (1 nil 6)) (ERR json-parse-error (1 nil 6)))
parse ("{\"a\":1,}" (ERR json-parse-error (1 nil 8)) (ERR json-parse-error (1 nil 8)) (ERR json-parse-error (1 nil 8)))
parse ("[1]x" (ERR json-trailing-content (1 nil 4)) (ERR json-trailing-content (1 nil 4)) (ERR json-trailing-content (1 nil 4)))
parse ("1 2" (ERR json-trailing-content (1 nil 3)) (ERR json-trailing-content (1 nil 3)) (ERR json-trailing-content (1 nil 3)))
parse ("\"Ã©æ—¥\"" "Ã©æ—¥" "Ã©æ—¥" "Ã©æ—¥")
parse ("123456789012345678901234567890" 123456789012345678901234567890 123456789012345678901234567890 123456789012345678901234567890)
parse ("1e400" (ERR json-number-out-of-range-error (1 nil 5)) (ERR json-number-out-of-range-error (1 nil 5)) (ERR json-number-out-of-range-error (1 nil 5)))
parse ("[
  1,
  x]" (ERR json-parse-error (3 nil 10)) (ERR json-parse-error (3 nil 10)) (ERR json-parse-error (3 nil 10)))
parse ("	[ 1 ] 
" [1] (1) [1])
parse ("{\"\":\"\"}" #s(hash-table test equal data ("" "")) ((## . "")) (: ""))
parse ("\"\\/\\b\\f\\n\\r\\t\"" "/
	" "/
	" "/
	")
parse-hash (2 1 [t] equal)
parse-bad-kw (ERR error ("One of :object-type, :array-type, :null-object or :false-object should be specified" 1))
parse-bad-kw2 (ERR error ("One of hash-table, alist or plist should be specified" x))
parse-bad-arg (ERR wrong-type-argument (stringp 1))
parse-buf (((a . 1)) 9 [2] 13 (ERR json-parse-error (1 nil 2)) 13)
parse-buf-err (ERR json-parse-error (2 nil 6))
parse-buf-eof (ERR json-end-of-file (1 nil 2))
ser (1 "1")
ser (-1.5 "-1.5")
ser (1.0e+INF (ERR error ("JSON does not allow Inf or NaN" 1.0e+INF)))
ser (0.0e+NaN (ERR error ("JSON does not allow Inf or NaN" 0.0e+NaN)))
ser (t "true")
ser (nil "{}")
ser (:null "null")
ser (:false "false")
ser ("a\"\\
Ã©æ—¥" "\"a\\\"\\\\\\n\\u0001ÁƒÀ©Á¦À—À¥\"")
ser (foo (ERR wrong-type-argument (json-value-p foo)))
ser ((1 2) (ERR wrong-type-argument (symbolp 1)))
ser (((a . 1) (b . [2])) "{\"a\":1,\"b\":[2]}")
ser ((:a 1 :b t) "{\"a\":1,\"b\":true}")
ser ([1 [2] "x"] "[1,[2],\"x\"]")
ser ([] "[]")
ser (#s(hash-table) "{}")
ser (1180591620717411303424 "1180591620717411303424")
ser (((a . 1) (a . 2)) "{\"a\":1}")
ser (((1 . 2)) (ERR wrong-type-argument (symbolp 1)))
ser ((a . b) (ERR wrong-type-argument (consp b)))
ser ((:a) (ERR wrong-type-argument (consp nil)))
ser (97 "97")
ser (100.0 "100.0")
ser (1e+100 "1e+100")
ser (-0.0 "-0.0")
ser ("Áˆ" (ERR wrong-type-argument (json-value-p "Áˆ")))
ser ([#<buffer *scratch*>] (ERR wrong-type-argument (json-value-p #<buffer *scratch*>)))
ser-obj "{\"k\":[1],\"ÁƒÀ©\":null}"
ser-kw ("[null,false]" "null" (ERR error ("One of :null-object or :false-object should be specified" alist)))
ins ("{\"a\":\"Ã©\"}" 10)
mb (nil "\"ÁƒÀ©\"" nil)
el-read (1 [1 t nil] ((a (b . 2))) "Ã©" :json-false (ERR json-end-of-file nil) (ERR end-of-buffer nil) (ERR json-number-format (2)) (ERR json-end-of-file nil))
el-enc ("1" "1.5" "true" "null" "false" "\"a\\\"Ã©\\n\"" "\"sym\"" "[1,2]" "[1,2]" "{\"a\":1}" "{\"a\":1}" "{\"z\":1,\"a\":2}" "{\"a\":1,\"b\":[2,3]}")
el-pretty "{
  \"a\": 1,
  \"b\": [
    1,
    2
  ],
  \"c\": {
    \"d\": \"e\"
  }
}"
el-bind ("a" (:F :N))
el-pp "{
  \"b\": 1,
  \"a\": [
    1,
    {
      \"c\": 2
    }
  ]
}"
