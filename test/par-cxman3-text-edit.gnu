("abc" 4 2)
("abcX" 5 2 (error wrong-type-argument (integer-or-marker-p "x")))
((error args-out-of-range (#<buffer  *temp*> 1 3)) "bc" 2 4)
