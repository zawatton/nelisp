((string-blank-p nil) (error wrong-type-argument (stringp nil)))
((string-blank-p "") (ok 0))
((string-blank-p " ") (ok 0))
((string-blank-p " 	
") (ok 0))
((string-blank-p "word") (ok nil))
((string-blank-p " word ") (ok nil))
((string-blank-p " ") (ok nil))
((string-blank-p (unibyte-string 32 9)) (ok 0))
((string-blank-p (unibyte-string 0 32)) (ok nil))
((string-blank-p 17) (error wrong-type-argument (stringp 17)))
((string-blank-p [32]) (error wrong-type-argument (stringp [32])))
((string-blank-p "
word
") (ok nil))
