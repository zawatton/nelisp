nil-zero nil
nil-empty nil
nil-positive (error error ("Start index out of bounds: 1"))
list-empty nil
list-range (b c)
list-tail (c)
vector [b c]
string "bc"
multibyte "λ"
unibyte "bc"
negative-start (c)
negative-end (a b)
backwards (error error ("End index out of bounds: 1"))
end-overflow (error error ("End index out of bounds: 9"))
wrong-sequence (error error ("Unsupported sequence: 42"))
wrong-index (error wrong-type-argument (number-or-marker-p "1"))
