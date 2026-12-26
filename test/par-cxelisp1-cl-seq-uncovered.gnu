endp-nil t
endp-cons nil
endp-dotted nil
endp-wrong (error wrong-type-argument (list 3 x))
fill-list ((1 9 9) (1 9 9))
fill-vector [1 8 8]
fill-string "axc"
replace ((8 9 3) (8 9 3) (8 9))
replace-ranges [1 7 8 4]
substitute-if (1 0 0)
nsubstitute ([1 2 9] [1 2 9])
find-if-not 3
position-if-not 1
stable-sort (error wrong-type-argument (listp 1))
