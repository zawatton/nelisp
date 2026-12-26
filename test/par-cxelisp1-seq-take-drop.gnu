drop-nil nil
drop-empty nil
drop-list (b c)
drop-all nil
drop-over nil
drop-vector [c]
drop-string "cd"
drop-multibyte "x"
drop-unibyte "bc"
drop-negative (a b c)
drop-wrong-count (error wrong-type-argument (integerp 1.5))
drop-wrong-seq (error wrong-type-argument 42)
take-nil nil
take-empty nil
take-list (a b)
take-all (a b c)
take-over (a b c)
take-vector [a b]
take-string "ab"
take-multibyte "λ"
take-unibyte "ab"
take-negative nil
take-wrong-count (error wrong-type-argument (integerp 1.5))
take-wrong-seq (error wrong-type-argument 42)
drop-while-nil nil
drop-while-list (a 3)
drop-while-none (a 1 2)
drop-while-all nil
drop-while-vector [a]
drop-while-string (error void-function (digit-char-p))
drop-while-multibyte "x"
drop-while-unibyte (error void-function (digit-char-p))
drop-while-bad-pred (error invalid-function 42)
drop-while-bad-seq (error wrong-type-argument 42)
drop-while-nil-pred (error void-function (nil))
drop-while-empty []
take-while-nil nil
take-while-list (1 2)
take-while-none nil
take-while-all (1 2 3)
take-while-vector [1 2]
take-while-string (error void-function (digit-char-p))
take-while-multibyte "λλ"
take-while-unibyte (error void-function (digit-char-p))
take-while-bad-pred (error invalid-function 42)
take-while-bad-seq (error wrong-type-argument 42)
take-while-nil-pred (error void-function (nil))
take-while-empty []
