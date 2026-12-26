(middle none insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil nil nil nil nil nil nil nil)
(middle none insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil nil nil nil nil nil nil nil)
(middle none insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(middle none insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil nil)
(middle none insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(middle none insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil nil nil nil nil nil nil nil)
(middle none insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil nil nil nil nil nil nil nil)
(middle none insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(middle none insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil nil)
(middle none delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil nil nil nil nil nil nil)
(middle none delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil nil nil nil nil nil nil)
(middle none delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil nil nil nil nil nil nil)
(middle none delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil nil nil nil nil nil nil)
(middle none delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(middle none delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil nil)
(middle none delete-all t (ok nil) t "" 1 1 1 1 1 t nil nil nil nil nil nil nil nil)
(middle none delete-all nil (ok nil) t "" 1 1 1 1 1 t nil nil nil nil nil nil nil nil)
(middle none delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil nil nil nil nil nil nil nil)
(middle none delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil nil nil nil nil nil nil nil)
(middle none delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(middle none delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil nil)
(middle none delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil nil nil nil nil nil nil nil)
(middle none delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil nil nil nil nil nil nil nil)
(middle none delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil nil nil nil nil nil nil nil)
(middle none delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil nil nil nil nil nil nil nil)
(middle both insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle both insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle both insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle both insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle both insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle both insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle both insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle both insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle both insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle both delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle both delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle both delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle both delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle both delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle both delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle both delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle both delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle both delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle both delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle both delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle both delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle both delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle both delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle both delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle both delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle before-only insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-only insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-only insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (b (6 6) 6 20 t "par-chn" 1 21)))
(middle before-only insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (b (6 6) 6 20 t "par-chn" 1 21)))
(middle before-only insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20)))
(middle before-only insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-only insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-only delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20)))
(middle before-only delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20)))
(middle before-only delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20)))
(middle before-only delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20)))
(middle before-only delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-only delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-only delete-all t (ok nil) t "" 1 1 1 1 1 t t nil nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20)))
(middle before-only delete-all nil (ok nil) t "" 1 1 1 1 1 t t nil nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20)))
(middle before-only delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20)))
(middle before-only delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20)))
(middle before-only delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-only delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-only delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20)))
(middle before-only delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20)))
(middle before-only delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20)))
(middle before-only delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20)))
(middle after-only insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle after-only insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle after-only insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle after-only insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle after-only insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle after-only insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle after-only insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle after-only insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle after-only insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle after-only delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle after-only delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle after-only delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle after-only delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle after-only delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle after-only delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle after-only delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle after-only delete-all nil (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle after-only delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil ((a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle after-only delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil ((a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle after-only delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle after-only delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle after-only delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil ((a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle after-only delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil ((a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle after-only delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil ((a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle after-only delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil ((a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle global insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 6 0) 6 20 t "par-chn" 1 21)))
(middle global insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 6 0) 6 20 t "par-chn" 1 21)))
(middle global insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil t t nil nil nil)
(middle global insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil t t nil nil nil)
(middle global insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 6 0) 6 20 t "par-chn" 1 21) (g (6 6) 6 20 t "par-chn" 1 21) (g (6 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 6 0) 6 20 t "par-chn" 1 21) (g (6 6) 6 20 t "par-chn" 1 21) (g (6 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 8 0) 8 22 t "par-chn" 1 23)))
(middle global insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil t t nil nil ((g (5 5) 5 19 t "par-chn" 1 20) (g (5 8 0) 8 22 t "par-chn" 1 23)))
(middle global insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil t t nil nil nil)
(middle global insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil t t nil nil nil)
(middle global delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil t t nil nil ((g (3 9) 5 19 t "par-chn" 1 20) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil t t nil nil ((g (3 9) 5 19 t "par-chn" 1 20) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil t t nil nil ((g (3 9) 5 19 t "par-chn" 1 20) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil t t nil nil ((g (3 9) 5 19 t "par-chn" 1 20) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil t t nil nil nil)
(middle global delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil t t nil nil nil)
(middle global delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil t t nil nil ((g (1 20) 5 19 t "par-chn" 1 20) (g (1 1 19) 1 0 t "par-chn" 1 1)))
(middle global delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil t t nil nil ((g (1 20) 5 19 t "par-chn" 1 20) (g (1 1 19) 1 0 t "par-chn" 1 1)))
(middle global delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil t t nil nil ((g (4 10) 5 19 t "par-chn" 1 20) (g (4 4 6) 4 13 t "par-chn" 1 14)))
(middle global delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil t t nil nil ((g (4 10) 5 19 t "par-chn" 1 20) (g (4 4 6) 4 13 t "par-chn" 1 14)))
(middle global delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil t t nil nil nil)
(middle global delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil t t nil nil nil)
(middle global delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil t t nil nil ((g (5 7) 5 19 t "par-chn" 1 20) (g (5 5 2) 5 17 t "par-chn" 1 18)))
(middle global delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil t t nil nil ((g (5 7) 5 19 t "par-chn" 1 20) (g (5 5 2) 5 17 t "par-chn" 1 18)))
(middle global delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil t t nil nil ((g (3 5) 5 19 t "par-chn" 1 20) (g (3 3 2) 3 17 t "par-chn" 1 18)))
(middle global delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil t t nil nil ((g (3 5) 5 19 t "par-chn" 1 20) (g (3 3 2) 3 17 t "par-chn" 1 18)))
(middle global-and-local insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil t nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (g (5 6 0) 6 20 t "par-chn" 1 21)))
(middle global-and-local insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil t nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (g (5 6 0) 6 20 t "par-chn" 1 21)))
(middle global-and-local insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil t nil nil nil)
(middle global-and-local insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil t nil nil nil)
(middle global-and-local insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (g (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22) (g (6 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (g (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22) (g (6 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil t nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22) (g (5 7 0) 7 21 t "par-chn" 1 22)))
(middle global-and-local insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil t nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23) (g (5 8 0) 8 22 t "par-chn" 1 23)))
(middle global-and-local insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil t nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23) (g (5 8 0) 8 22 t "par-chn" 1 23)))
(middle global-and-local insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil t nil nil nil)
(middle global-and-local insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil t nil nil nil)
(middle global-and-local delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil t nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global-and-local delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil t nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global-and-local delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil t nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global-and-local delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil t nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14) (g (3 3 6) 3 13 t "par-chn" 1 14)))
(middle global-and-local delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil t nil nil nil)
(middle global-and-local delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil t nil nil nil)
(middle global-and-local delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil t nil nil ((a (1 1 19) 1 0 t "par-chn" 1 1) (g (1 1 19) 1 0 t "par-chn" 1 1)))
(middle global-and-local delete-all nil (ok nil) t "" 1 1 1 1 1 t nil t nil nil t nil nil ((a (1 1 19) 1 0 t "par-chn" 1 1) (g (1 1 19) 1 0 t "par-chn" 1 1)))
(middle global-and-local delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil t nil nil ((a (4 4 6) 4 13 t "par-chn" 1 14) (g (4 4 6) 4 13 t "par-chn" 1 14)))
(middle global-and-local delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil t nil nil ((a (4 4 6) 4 13 t "par-chn" 1 14) (g (4 4 6) 4 13 t "par-chn" 1 14)))
(middle global-and-local delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil t nil nil t nil nil nil)
(middle global-and-local delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil t nil nil nil)
(middle global-and-local delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil t nil nil ((a (5 5 2) 5 17 t "par-chn" 1 18) (g (5 5 2) 5 17 t "par-chn" 1 18)))
(middle global-and-local delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil t nil nil ((a (5 5 2) 5 17 t "par-chn" 1 18) (g (5 5 2) 5 17 t "par-chn" 1 18)))
(middle global-and-local delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil t nil nil ((a (3 3 2) 3 17 t "par-chn" 1 18) (g (3 3 2) 3 17 t "par-chn" 1 18)))
(middle global-and-local delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil t nil nil ((a (3 3 2) 3 17 t "par-chn" 1 18) (g (3 3 2) 3 17 t "par-chn" 1 18)))
(middle lambda-value insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil ((l (5 6 0) 6 20 t "par-chn" 1 21)))
(middle lambda-value insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil ((l (5 6 0) 6 20 t "par-chn" 1 21)))
(middle lambda-value insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle lambda-value insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle lambda-value insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 6 0) 6 20 t "par-chn" 1 21) (l (6 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 6 0) 6 20 t "par-chn" 1 21) (l (6 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((l (5 7 0) 7 21 t "par-chn" 1 22)))
(middle lambda-value insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil ((l (5 8 0) 8 22 t "par-chn" 1 23)))
(middle lambda-value insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil ((l (5 8 0) 8 22 t "par-chn" 1 23)))
(middle lambda-value insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle lambda-value insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle lambda-value delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((l (3 3 6) 3 13 t "par-chn" 1 14)))
(middle lambda-value delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((l (3 3 6) 3 13 t "par-chn" 1 14)))
(middle lambda-value delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((l (3 3 6) 3 13 t "par-chn" 1 14)))
(middle lambda-value delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((l (3 3 6) 3 13 t "par-chn" 1 14)))
(middle lambda-value delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle lambda-value delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle lambda-value delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil ((l (1 1 19) 1 0 t "par-chn" 1 1)))
(middle lambda-value delete-all nil (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil ((l (1 1 19) 1 0 t "par-chn" 1 1)))
(middle lambda-value delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil ((l (4 4 6) 4 13 t "par-chn" 1 14)))
(middle lambda-value delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil ((l (4 4 6) 4 13 t "par-chn" 1 14)))
(middle lambda-value delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle lambda-value delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle lambda-value delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil ((l (5 5 2) 5 17 t "par-chn" 1 18)))
(middle lambda-value delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil ((l (5 5 2) 5 17 t "par-chn" 1 18)))
(middle lambda-value delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil ((l (3 3 2) 3 17 t "par-chn" 1 18)))
(middle lambda-value delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil ((l (3 3 2) 3 17 t "par-chn" 1 18)))
(middle closure-list insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle closure-list insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle closure-list insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20) (c (1 6 6) 6 20 t "par-chn" 1 21)))
(middle closure-list insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20) (c (1 6 6) 6 20 t "par-chn" 1 21)))
(middle closure-list insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil ((c (1 5 5) 5 19 t "par-chn" 1 20)))
(middle closure-list insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle closure-list insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle closure-list delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((c (1 3 9) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((c (1 3 9) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((c (1 3 9) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((c (1 3 9) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle closure-list delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle closure-list delete-all t (ok nil) t "" 1 1 1 1 1 t t nil nil nil nil nil nil ((c (1 1 20) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-all nil (ok nil) t "" 1 1 1 1 1 t t nil nil nil nil nil nil ((c (1 1 20) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil ((c (1 4 10) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil ((c (1 4 10) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle closure-list delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle closure-list delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil ((c (1 5 7) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil ((c (1 5 7) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil ((c (1 3 5) 5 19 t "par-chn" 1 20)))
(middle closure-list delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil ((c (1 3 5) 5 19 t "par-chn" 1 20)))
(middle inhibited insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil t nil nil)
(middle inhibited insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil t nil nil)
(middle inhibited insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil t nil nil)
(middle inhibited insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil t nil nil)
(middle inhibited insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil t nil nil)
(middle inhibited insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil t nil nil)
(middle inhibited insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil t nil nil)
(middle inhibited insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil t nil nil)
(middle inhibited insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil t nil nil)
(middle inhibited delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil t nil nil)
(middle inhibited delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil t nil nil)
(middle inhibited delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil t nil nil)
(middle inhibited delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil t nil nil)
(middle inhibited delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil t nil nil)
(middle inhibited delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil t nil nil)
(middle inhibited delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil t nil nil)
(middle inhibited delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil nil nil t nil nil)
(middle inhibited delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil t nil nil)
(middle inhibited delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil t nil nil)
(middle inhibited delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil t nil nil)
(middle inhibited delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil t nil nil)
(middle inhibited delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil t nil nil)
(middle inhibited delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil t nil nil)
(middle inhibited delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil t nil nil)
(middle inhibited delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil t nil nil)
(middle first-change insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil nil)
(middle first-change insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil nil)
(middle first-change insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil nil t nil nil nil nil nil)
(middle first-change insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil t nil nil nil nil nil)
(middle first-change insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil nil t nil nil nil nil nil)
(middle first-change insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil nil)
(middle first-change insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil nil)
(middle first-change insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil nil)
(middle first-change insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil nil)
(middle first-change insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil nil t nil nil nil nil nil)
(middle first-change insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil t nil nil nil nil nil)
(middle first-change insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil nil t nil nil nil nil nil)
(middle first-change delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil t nil nil nil nil nil)
(middle first-change delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil t nil nil nil nil nil)
(middle first-change delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil t nil nil nil nil nil)
(middle first-change delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil nil t nil nil nil nil nil)
(middle first-change delete-all t (ok nil) t "" 1 1 1 1 1 t nil nil t nil nil nil nil nil)
(middle first-change delete-all nil (ok nil) t "" 1 1 1 1 1 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil nil t nil nil nil nil nil)
(middle first-change delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil nil t nil nil nil nil nil)
(middle first-change delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil nil t nil nil nil nil nil)
(middle first-change delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil nil t nil nil nil nil nil)
(middle first-change delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil nil t nil nil nil nil nil)
(middle first-change delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil nil t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20)))
(middle first-change-all insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle first-change-all insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle first-change-all insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(middle first-change-all insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t t nil nil nil nil nil)
(middle first-change-all insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle first-change-all insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle first-change-all insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle first-change-all insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(middle first-change-all insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t t nil nil nil nil nil)
(middle first-change-all delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle first-change-all delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle first-change-all delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle first-change-all delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle first-change-all delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(middle first-change-all delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t t nil nil nil nil nil)
(middle first-change-all delete-all t (ok nil) t "" 1 1 1 1 1 t t t t nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle first-change-all delete-all nil (ok nil) t "" 1 1 1 1 1 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle first-change-all delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t t nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle first-change-all delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle first-change-all delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(middle first-change-all delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t t nil nil nil nil nil)
(middle first-change-all delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t t nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle first-change-all delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle first-change-all delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t t nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle first-change-all delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t t nil nil nil nil ((f nil 5 19 t "par-chn" 1 20) (b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle before-errors insert-string t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-string nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-multibyte t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-multibyte nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-char-object t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-char-object nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-errors insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-errors insert-two t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-two nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-propertized t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-propertized nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-inherit t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-inherit nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-markers t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-markers nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-char-n t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-char-n nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-errors insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-errors delete-forward t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-forward nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-reversed t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-reversed nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-errors delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-errors delete-all t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-all nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-markers t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-markers nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-errors delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-errors delete-char t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-char nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-back t (error (error "boom")) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle before-errors delete-back nil (error (error "boom")) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil ((boom nil 5 19 t "par-chn" 1 20)))
(middle after-errors insert-string t (error (wrong-type-argument a 1)) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-string nil (error (wrong-type-argument a 1)) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-multibyte t (error (wrong-type-argument a 1)) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-multibyte nil (error (wrong-type-argument a 1)) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-char-object t (error (wrong-type-argument a 1)) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 6 20 t "par-chn" 1 21)))
(middle after-errors insert-char-object nil (error (wrong-type-argument a 1)) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 6 20 t "par-chn" 1 21)))
(middle after-errors insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle after-errors insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle after-errors insert-two t (error (wrong-type-argument a 1)) t "one xtwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 6 20 t "par-chn" 1 21)))
(middle after-errors insert-two nil (error (wrong-type-argument a 1)) t "one xtwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 6 20 t "par-chn" 1 21)))
(middle after-errors insert-propertized t (error (wrong-type-argument a 1)) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-propertized nil (error (wrong-type-argument a 1)) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-inherit t (error (wrong-type-argument a 1)) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-inherit nil (error (wrong-type-argument a 1)) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-markers t (error (wrong-type-argument a 1)) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-markers nil (error (wrong-type-argument a 1)) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 7 21 t "par-chn" 1 22)))
(middle after-errors insert-char-n t (error (wrong-type-argument a 1)) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 8 22 t "par-chn" 1 23)))
(middle after-errors insert-char-n nil (error (wrong-type-argument a 1)) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (boom nil 8 22 t "par-chn" 1 23)))
(middle after-errors insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle after-errors insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle after-errors delete-forward t (error (wrong-type-argument a 1)) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (boom nil 3 13 t "par-chn" 1 14)))
(middle after-errors delete-forward nil (error (wrong-type-argument a 1)) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (boom nil 3 13 t "par-chn" 1 14)))
(middle after-errors delete-reversed t (error (wrong-type-argument a 1)) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (boom nil 3 13 t "par-chn" 1 14)))
(middle after-errors delete-reversed nil (error (wrong-type-argument a 1)) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (boom nil 3 13 t "par-chn" 1 14)))
(middle after-errors delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle after-errors delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle after-errors delete-all t (error (wrong-type-argument a 1)) t "" 1 1 1 1 1 t t nil nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (boom nil 1 0 t "par-chn" 1 1)))
(middle after-errors delete-all nil (error (wrong-type-argument a 1)) t "" 1 1 1 1 1 t t nil nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (boom nil 1 0 t "par-chn" 1 1)))
(middle after-errors delete-markers t (error (wrong-type-argument a 1)) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (boom nil 4 13 t "par-chn" 1 14)))
(middle after-errors delete-markers nil (error (wrong-type-argument a 1)) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (boom nil 4 13 t "par-chn" 1 14)))
(middle after-errors delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle after-errors delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle after-errors delete-char t (error (wrong-type-argument a 1)) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (boom nil 5 17 t "par-chn" 1 18)))
(middle after-errors delete-char nil (error (wrong-type-argument a 1)) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (boom nil 5 17 t "par-chn" 1 18)))
(middle after-errors delete-back t (error (wrong-type-argument a 1)) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (boom nil 3 17 t "par-chn" 1 18)))
(middle after-errors delete-back nil (error (wrong-type-argument a 1)) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (boom nil 3 17 t "par-chn" 1 18)))
(middle before-throws insert-string t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-string nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-multibyte t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-multibyte nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-char-object t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-char-object nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-throws insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-throws insert-two t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-two nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-propertized t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-propertized nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-inherit t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-inherit nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-markers t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-markers nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-char-n t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-char-n nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-throws insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-throws delete-forward t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-forward nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-reversed t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-reversed nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-throws delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-throws delete-all t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-all nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-markers t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-markers nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-throws delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-throws delete-char t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-char nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-back t out t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-throws delete-back nil out t "one two
three four
" 5 1 20 4 10 nil nil nil nil nil nil nil nil ((throw nil 5 19 t "par-chn" 1 20)))
(middle before-inserts insert-string t (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-string nil (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-multibyte t (ok nil) t "<<one é漢two
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-multibyte nil (ok nil) t "<<one é漢two
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-char-object t (ok nil) t "<<one ztwo
three four
" 8 1 23 6 13 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 8 0) 8 22 t "par-chn" 1 23)))
(middle before-inserts insert-char-object nil (ok nil) t "<<one ztwo
three four
" 8 1 23 6 13 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 8 0) 8 22 t "par-chn" 1 23)))
(middle before-inserts insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-inserts insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-inserts insert-two t (ok nil) t "<<<<one xytwo
three four
" 11 1 26 8 16 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 8 0) 8 22 t "par-chn" 1 23) (i nil 10 24 t "par-chn" 1 25) (a (8 11 0) 11 25 t "par-chn" 1 26)))
(middle before-inserts insert-two nil (ok nil) t "<<<<one xytwo
three four
" 11 1 26 8 16 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 8 0) 8 22 t "par-chn" 1 23) (i nil 10 24 t "par-chn" 1 25) (a (8 11 0) 11 25 t "par-chn" 1 26)))
(middle before-inserts insert-propertized t (ok nil) t "<<one pqtwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-propertized nil (ok nil) t "<<one pqtwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-inherit t (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-inherit nil (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-markers t (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-markers nil (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(middle before-inserts insert-char-n t (ok nil) t "<<one ---two
three four
" 10 1 25 6 15 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 10 0) 10 24 t "par-chn" 1 25)))
(middle before-inserts insert-char-n nil (ok nil) t "<<one ---two
three four
" 10 1 25 6 15 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 10 0) 10 24 t "par-chn" 1 25)))
(middle before-inserts insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-inserts insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-inserts delete-forward t (ok nil) t "<<onthree four
" 5 1 16 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 6) 5 15 t "par-chn" 1 16)))
(middle before-inserts delete-forward nil (ok nil) t "<<onthree four
" 5 1 16 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 6) 5 15 t "par-chn" 1 16)))
(middle before-inserts delete-reversed t (ok nil) t "<<onthree four
" 5 1 16 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 6) 5 15 t "par-chn" 1 16)))
(middle before-inserts delete-reversed nil (ok nil) t "<<onthree four
" 5 1 16 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 6) 5 15 t "par-chn" 1 16)))
(middle before-inserts delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-inserts delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-inserts delete-all t (ok nil) t "r
" 1 1 3 1 1 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (1 1 19) 1 2 t "par-chn" 1 3)))
(middle before-inserts delete-all nil (ok nil) t "r
" 1 1 3 1 1 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (1 1 19) 1 2 t "par-chn" 1 3)))
(middle before-inserts delete-markers t (ok nil) t "<<onehree four
" 6 1 16 6 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (6 6 6) 6 15 t "par-chn" 1 16)))
(middle before-inserts delete-markers nil (ok nil) t "<<onehree four
" 6 1 16 6 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (6 6 6) 6 15 t "par-chn" 1 16)))
(middle before-inserts delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-inserts delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-inserts delete-char t (ok nil) t "<<one o
three four
" 7 1 20 6 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 7 2) 7 19 t "par-chn" 1 20)))
(middle before-inserts delete-char nil (ok nil) t "<<one o
three four
" 7 1 20 6 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 7 2) 7 19 t "par-chn" 1 20)))
(middle before-inserts delete-back t (ok nil) t "<<ontwo
three four
" 5 1 20 5 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 2) 5 19 t "par-chn" 1 20)))
(middle before-inserts delete-back nil (ok nil) t "<<ontwo
three four
" 5 1 20 5 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 2) 5 19 t "par-chn" 1 20)))
(middle before-deletes insert-string t (ok nil) t "xytwo
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-string nil (ok nil) t "xytwo
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-multibyte t (ok nil) t "é漢two
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-multibyte nil (ok nil) t "é漢two
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-char-object t (ok nil) t "ztwo
three four
" 2 1 17 1 7 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 2 0) 2 16 t "par-chn" 1 17)))
(middle before-deletes insert-char-object nil (ok nil) t "ztwo
three four
" 2 1 17 1 7 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 2 0) 2 16 t "par-chn" 1 17)))
(middle before-deletes insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-deletes insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-deletes insert-two t (ok nil) t "y
three four
" 2 1 14 1 4 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 2 0) 2 16 t "par-chn" 1 17) (d nil 1 12 t "par-chn" 1 13) (a (2 2 0) 2 13 t "par-chn" 1 14)))
(middle before-deletes insert-two nil (ok nil) t "y
three four
" 2 1 14 1 4 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 2 0) 2 16 t "par-chn" 1 17) (d nil 1 12 t "par-chn" 1 13) (a (2 2 0) 2 13 t "par-chn" 1 14)))
(middle before-deletes insert-propertized t (ok nil) t "pqtwo
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-propertized nil (ok nil) t "pqtwo
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-inherit t (ok nil) t "xytwo
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-inherit nil (ok nil) t "xytwo
three four
" 3 1 18 1 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-markers t (ok nil) t "xytwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-markers nil (ok nil) t "xytwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (5 3 0) 3 17 t "par-chn" 1 18)))
(middle before-deletes insert-char-n t (ok nil) t "---two
three four
" 4 1 19 1 9 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 4 0) 4 18 t "par-chn" 1 19)))
(middle before-deletes insert-char-n nil (ok nil) t "---two
three four
" 4 1 19 1 9 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 4 0) 4 18 t "par-chn" 1 19)))
(middle before-deletes insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-deletes insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-deletes delete-forward t (ok nil) t "ree four
" 1 1 10 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 6) 1 9 t "par-chn" 1 10)))
(middle before-deletes delete-forward nil (ok nil) t "ree four
" 1 1 10 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 6) 1 9 t "par-chn" 1 10)))
(middle before-deletes delete-reversed t (ok nil) t "ree four
" 1 1 10 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 6) 1 9 t "par-chn" 1 10)))
(middle before-deletes delete-reversed nil (ok nil) t "ree four
" 1 1 10 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 6) 1 9 t "par-chn" 1 10)))
(middle before-deletes delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-deletes delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-deletes delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 15) 1 0 t "par-chn" 1 1)))
(middle before-deletes delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 15) 1 0 t "par-chn" 1 1)))
(middle before-deletes delete-markers t (ok nil) t "ree four
" 1 1 10 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 6) 1 9 t "par-chn" 1 10)))
(middle before-deletes delete-markers nil (ok nil) t "ree four
" 1 1 10 1 1 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 6) 1 9 t "par-chn" 1 10)))
(middle before-deletes delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-deletes delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-deletes delete-char t (ok nil) t "o
three four
" 1 1 14 1 4 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 2) 1 13 t "par-chn" 1 14)))
(middle before-deletes delete-char nil (ok nil) t "o
three four
" 1 1 14 1 4 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 2) 1 13 t "par-chn" 1 14)))
(middle before-deletes delete-back t (ok nil) t "o
three four
" 1 1 14 1 4 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 2) 1 13 t "par-chn" 1 14)))
(middle before-deletes delete-back nil (ok nil) t "o
three four
" 1 1 14 1 4 t t t nil nil nil nil nil ((d nil 1 15 t "par-chn" 1 16) (a (1 1 2) 1 13 t "par-chn" 1 14)))
(middle before-moves insert-string t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-string nil (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-multibyte t (ok nil) t "é漢one two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-multibyte nil (ok nil) t "é漢one two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-char-object t (ok nil) t "zone two
three four
" 2 1 21 5 11 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21)))
(middle before-moves insert-char-object nil (ok nil) t "zone two
three four
" 2 1 21 5 11 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21)))
(middle before-moves insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-moves insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-moves insert-two t (ok nil) t "yxone two
three four
" 2 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 2 0) 2 20 t "par-chn" 1 21) (m nil 1 20 t "par-chn" 1 21) (a (2 2 0) 2 21 t "par-chn" 1 22)))
(middle before-moves insert-two nil (ok nil) t "yxone two
three four
" 2 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 2 0) 2 20 t "par-chn" 1 21) (m nil 1 20 t "par-chn" 1 21) (a (2 2 0) 2 21 t "par-chn" 1 22)))
(middle before-moves insert-propertized t (ok nil) t "pqone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-propertized nil (ok nil) t "pqone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-inherit t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-inherit nil (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-markers t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-markers nil (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 3 0) 3 21 t "par-chn" 1 22)))
(middle before-moves insert-char-n t (ok nil) t "---one two
three four
" 4 1 23 7 13 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (1 4 0) 4 22 t "par-chn" 1 23)))
(middle before-moves insert-char-n nil (ok nil) t "---one two
three four
" 4 1 23 7 13 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (1 4 0) 4 22 t "par-chn" 1 23)))
(middle before-moves insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-moves insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-moves delete-forward t (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(middle before-moves delete-forward nil (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(middle before-moves delete-reversed t (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(middle before-moves delete-reversed nil (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(middle before-moves delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-moves delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-moves delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-moves delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-moves delete-markers t (ok nil) t "onehree four
" 1 1 14 4 4 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (4 4 6) 1 13 t "par-chn" 1 14)))
(middle before-moves delete-markers nil (ok nil) t "onehree four
" 1 1 14 4 4 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (4 4 6) 1 13 t "par-chn" 1 14)))
(middle before-moves delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-moves delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-moves delete-char t (ok nil) t "one o
three four
" 1 1 18 4 8 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 5 2) 1 17 t "par-chn" 1 18)))
(middle before-moves delete-char nil (ok nil) t "one o
three four
" 1 1 18 4 8 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (5 5 2) 1 17 t "par-chn" 1 18)))
(middle before-moves delete-back t (ok nil) t "ontwo
three four
" 1 1 18 3 8 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (3 3 2) 1 17 t "par-chn" 1 18)))
(middle before-moves delete-back nil (ok nil) t "ontwo
three four
" 1 1 18 3 8 t t t nil nil nil nil nil ((m nil 1 19 t "par-chn" 1 20) (a (3 3 2) 1 17 t "par-chn" 1 18)))
(middle before-narrows insert-string t (ok nil) t "one xyt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-string nil (ok nil) t "one xyt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-multibyte t (ok nil) t "one é漢t" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-multibyte nil (ok nil) t "one é漢t" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-char-object t (ok nil) t "one zt" 6 1 7 4 11 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 6 0) 6 20 t "par-chn" 1 7)))
(middle before-narrows insert-char-object nil (ok nil) t "one zt" 6 1 7 4 11 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 6 0) 6 20 t "par-chn" 1 7)))
(middle before-narrows insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-narrows insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-narrows insert-two t (ok nil) t "one xy" 7 1 7 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 6 0) 6 20 t "par-chn" 1 7) (n nil 6 20 t "par-chn" 1 6) (a (6 7 0) 7 21 t "par-chn" 1 7)))
(middle before-narrows insert-two nil (ok nil) t "one xy" 7 1 7 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 6 0) 6 20 t "par-chn" 1 7) (n nil 6 20 t "par-chn" 1 6) (a (6 7 0) 7 21 t "par-chn" 1 7)))
(middle before-narrows insert-propertized t (ok nil) t "one pqt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-propertized nil (ok nil) t "one pqt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-inherit t (ok nil) t "one xyt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-inherit nil (ok nil) t "one xyt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-markers t (ok nil) t "one xyt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-markers nil (ok nil) t "one xyt" 7 1 8 4 12 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 7 0) 7 21 t "par-chn" 1 8)))
(middle before-narrows insert-char-n t (ok nil) t "one ---t" 8 1 9 4 13 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 8 0) 8 22 t "par-chn" 1 9)))
(middle before-narrows insert-char-n nil (ok nil) t "one ---t" 8 1 9 4 13 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 8 0) 8 22 t "par-chn" 1 9)))
(middle before-narrows insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-narrows insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-narrows delete-forward t (ok nil) t "on" 3 1 3 3 7 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (3 3 3) 3 16 t "par-chn" 1 3)))
(middle before-narrows delete-forward nil (ok nil) t "on" 3 1 3 3 7 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (3 3 3) 3 16 t "par-chn" 1 3)))
(middle before-narrows delete-reversed t (ok nil) t "on" 3 1 3 3 7 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (3 3 3) 3 16 t "par-chn" 1 3)))
(middle before-narrows delete-reversed nil (ok nil) t "on" 3 1 3 3 7 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (3 3 3) 3 16 t "par-chn" 1 3)))
(middle before-narrows delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-narrows delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-narrows delete-all t (ok nil) t "" 1 1 1 1 5 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (1 1 5) 1 14 t "par-chn" 1 1)))
(middle before-narrows delete-all nil (ok nil) t "" 1 1 1 1 5 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (1 1 5) 1 14 t "par-chn" 1 1)))
(middle before-narrows delete-markers t (ok nil) t "one" 4 1 4 4 8 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (4 4 2) 4 17 t "par-chn" 1 4)))
(middle before-narrows delete-markers nil (ok nil) t "one" 4 1 4 4 8 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (4 4 2) 4 17 t "par-chn" 1 4)))
(middle before-narrows delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-narrows delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-narrows delete-char t (ok nil) t "one " 5 1 5 4 9 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 5 1) 5 18 t "par-chn" 1 5)))
(middle before-narrows delete-char nil (ok nil) t "one " 5 1 5 4 9 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (5 5 1) 5 18 t "par-chn" 1 5)))
(middle before-narrows delete-back t (ok nil) t "ont" 3 1 4 3 8 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (3 3 2) 3 17 t "par-chn" 1 4)))
(middle before-narrows delete-back nil (ok nil) t "ont" 3 1 4 3 8 t t t nil nil nil nil nil ((n nil 5 19 t "par-chn" 1 6) (a (3 3 2) 3 17 t "par-chn" 1 4)))
(middle before-switches insert-string t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-string nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-multibyte t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-multibyte nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-char-object t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-char-object nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-two t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-two nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-propertized t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-propertized nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-inherit t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-inherit nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-markers t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-markers nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-char-n t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-char-n nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-forward t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-forward nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-reversed t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-reversed nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-all t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-all nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-markers t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-markers nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-char t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-char nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-switches delete-back t (ok nil) nil "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-switches delete-back nil (ok nil) nil "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-adds-after insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle before-adds-after insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle before-adds-after insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-adds-after insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-adds-after insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-adds-after insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle before-adds-after insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle before-adds-after insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-adds-after insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-adds-after delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-adds-after delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-adds-after delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-adds-after delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-adds-after delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-adds-after delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-adds-after delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-adds-after delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-adds-after delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle before-adds-after delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle before-adds-after delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle before-adds-after delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle before-adds-after delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle before-adds-after delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle before-adds-after delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle before-adds-after delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle before-removes-after insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-removes-after insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-removes-after insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t nil nil nil nil nil nil nil)
(middle before-removes-after insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-removes-after insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-removes-after delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-removes-after delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-removes-after delete-all t (ok nil) t "" 1 1 1 1 1 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-all nil (ok nil) t "" 1 1 1 1 1 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-removes-after delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-removes-after delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil nil)
(middle before-removes-after delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t nil nil nil nil nil nil nil)
(middle before-collects insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle before-collects insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle before-collects insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-collects insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-collects insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-collects insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle before-collects insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle before-collects insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-collects insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-collects delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-collects delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-collects delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-collects delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle before-collects delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-collects delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-collects delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-collects delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-collects delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle before-collects delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle before-collects delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle before-collects delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle before-collects delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle before-collects delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle before-collects delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle before-collects delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle before-combines insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil nil)
(pending ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle before-combines insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil nil)
(pending ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle before-combines insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle before-combines insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil nil)
(pending ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle before-combines insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil nil)
(pending ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle before-combines insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle before-combines delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle before-combines delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle before-combines delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle before-combines delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil nil)
(pending ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-combines delete-all nil (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil nil)
(pending ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle before-combines delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil nil)
(pending ((a (4 1 3) 4 13 t "par-chn" 1 14)))
(middle before-combines delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil nil)
(pending ((a (4 1 3) 4 13 t "par-chn" 1 14)))
(middle before-combines delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(pending nil)
(middle before-combines delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil nil)
(pending ((a (5 3 0) 5 17 t "par-chn" 1 18)))
(middle before-combines delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil nil)
(pending ((a (5 3 0) 5 17 t "par-chn" 1 18)))
(middle before-combines delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 0) 3 17 t "par-chn" 1 18)))
(middle before-combines delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 0) 3 17 t "par-chn" 1 18)))
(middle combine insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil nil)
(pending ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle combine insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil nil)
(pending ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle combine insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(pending nil)
(middle combine insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(pending nil)
(middle combine insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil nil)
(pending ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle combine insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil nil)
(pending ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle combine insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil nil)
(pending ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle combine insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(pending nil)
(middle combine insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(pending nil)
(middle combine delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle combine delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle combine delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle combine delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 4) 3 13 t "par-chn" 1 14)))
(middle combine delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(pending nil)
(middle combine delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(pending nil)
(middle combine delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil nil)
(pending ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle combine delete-all nil (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil nil)
(pending ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle combine delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil nil)
(pending ((a (4 1 3) 4 13 t "par-chn" 1 14)))
(middle combine delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil nil)
(pending ((a (4 1 3) 4 13 t "par-chn" 1 14)))
(middle combine delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(pending nil)
(middle combine delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(pending nil)
(middle combine delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil nil)
(pending ((a (5 3 0) 5 17 t "par-chn" 1 18)))
(middle combine delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil nil)
(pending ((a (5 3 0) 5 17 t "par-chn" 1 18)))
(middle combine delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 0) 3 17 t "par-chn" 1 18)))
(middle combine delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil nil)
(pending ((a (3 1 0) 3 17 t "par-chn" 1 18)))
(middle read-only insert-string t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-string nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-multibyte t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-multibyte nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-char-object t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-char-object nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-two t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-two nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-propertized t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-propertized nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-inherit t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-inherit nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-markers t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-markers nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-char-n t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-char-n nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-forward t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-forward nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-reversed t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-reversed nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-all t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-all nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-markers t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-markers nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-char t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-char nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle read-only delete-back t (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 t t nil nil nil nil nil nil nil)
(middle read-only delete-back nil (error (buffer-read-only #<buffer par-chn>)) t "one two
three four
" 5 1 20 4 10 nil t nil nil nil nil nil nil nil)
(middle overlay-hooks insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (o (t 5 6 0) 6 20 t "par-chn" 1 21)))
(middle overlay-hooks insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (o (t 5 6 0) 6 20 t "par-chn" 1 21)))
(middle overlay-hooks insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle overlay-hooks insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle overlay-hooks insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (o (t 5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (o (nil 6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22) (o (t 6 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (o (t 5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (o (nil 6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22) (o (t 6 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(middle overlay-hooks insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23) (o (t 5 8 0) 8 22 t "par-chn" 1 23)))
(middle overlay-hooks insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23) (o (t 5 8 0) 8 22 t "par-chn" 1 23)))
(middle overlay-hooks insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle overlay-hooks insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle overlay-hooks delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (o (nil 3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14) (o (t 3 3 6) 3 13 t "par-chn" 1 14)))
(middle overlay-hooks delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (o (nil 3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14) (o (t 3 3 6) 3 13 t "par-chn" 1 14)))
(middle overlay-hooks delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (o (nil 3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14) (o (t 3 3 6) 3 13 t "par-chn" 1 14)))
(middle overlay-hooks delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (o (nil 3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14) (o (t 3 3 6) 3 13 t "par-chn" 1 14)))
(middle overlay-hooks delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle overlay-hooks delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle overlay-hooks delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (o (nil 1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1) (o (t 1 1 19) 1 0 t "par-chn" 1 1)))
(middle overlay-hooks delete-all nil (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (o (nil 1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1) (o (t 1 1 19) 1 0 t "par-chn" 1 1)))
(middle overlay-hooks delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (o (nil 4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14) (o (t 4 4 6) 4 13 t "par-chn" 1 14)))
(middle overlay-hooks delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (o (nil 4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14) (o (t 4 4 6) 4 13 t "par-chn" 1 14)))
(middle overlay-hooks delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(middle overlay-hooks delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil t t nil nil nil nil nil nil)
(middle overlay-hooks delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (o (nil 5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18) (o (t 5 5 2) 5 17 t "par-chn" 1 18)))
(middle overlay-hooks delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (o (nil 5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18) (o (t 5 5 2) 5 17 t "par-chn" 1 18)))
(middle overlay-hooks delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (o (nil 3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18) (o (t 3 3 2) 3 17 t "par-chn" 1 18)))
(middle overlay-hooks delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (o (nil 3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18) (o (t 3 3 2) 3 17 t "par-chn" 1 18)))
(middle text-hooks insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle text-hooks insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle text-hooks insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle text-hooks insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle text-hooks insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil nil ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle text-hooks insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle text-hooks insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil nil ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle text-hooks insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle text-hooks insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle text-hooks delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((t (3 9) 5 19 nil "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle text-hooks delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((t (3 9) 5 19 nil "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle text-hooks delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((t (3 9) 5 19 nil "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle text-hooks delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil nil ((t (3 9) 5 19 nil "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle text-hooks delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle text-hooks delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle text-hooks delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil ((t (1 20) 5 19 nil "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle text-hooks delete-all nil (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil nil ((t (1 20) 5 19 nil "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle text-hooks delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil ((t (4 10) 5 19 nil "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle text-hooks delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil nil ((t (4 10) 5 19 nil "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle text-hooks delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil nil nil)
(middle text-hooks delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil nil nil)
(middle text-hooks delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil ((t (5 7) 5 19 nil "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle text-hooks delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil nil ((t (5 7) 5 19 nil "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle text-hooks delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil ((t (3 5) 5 19 nil "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle text-hooks delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil nil ((t (3 5) 5 19 nil "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle undo insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-string nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 2 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-multibyte t (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-multibyte nil (ok nil) t "one é漢two
three four
" 7 1 22 4 12 t nil t nil nil nil nil 2 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil 1 ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle undo insert-char-object nil (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil 2 ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(middle undo insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(middle undo insert-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil 0 nil)
(middle undo insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-two nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 2 ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-propertized nil (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 2 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-inherit nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 2 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-markers nil (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 2 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(middle undo insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil 1 ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle undo insert-char-n nil (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil 2 ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(middle undo insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(middle undo insert-char-zero nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil 0 nil)
(middle undo delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle undo delete-forward nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil 3 ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle undo delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle undo delete-reversed nil (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil 3 ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(middle undo delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(middle undo delete-empty nil (ok nil) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil 0 nil)
(middle undo delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil 3 ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle undo delete-all nil (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil 4 ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(middle undo delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil 1 ((a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle undo delete-markers nil (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil 2 ((a (4 4 6) 4 13 t "par-chn" 1 14)))
(middle undo delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(middle undo delete-out nil (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 nil nil t nil nil nil nil 0 nil)
(middle undo delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil 1 ((a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle undo delete-char nil (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil 2 ((a (5 5 2) 5 17 t "par-chn" 1 18)))
(middle undo delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil 2 ((a (3 3 2) 3 17 t "par-chn" 1 18)))
(middle undo delete-back nil (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil 3 ((a (3 3 2) 3 17 t "par-chn" 1 18)))
(start none insert-string t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil nil nil nil nil nil nil nil)
(start none insert-multibyte t (ok nil) t "é漢one two
three four
" 3 1 22 6 12 t nil nil nil nil nil nil nil nil)
(start none insert-char-object t (ok nil) t "zone two
three four
" 2 1 21 5 11 t nil nil nil nil nil nil nil nil)
(start none insert-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t nil nil nil nil nil nil nil nil)
(start none insert-two t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil nil nil nil nil nil nil nil)
(start none insert-propertized t (ok nil) t "pqone two
three four
" 3 1 22 6 12 t nil nil nil nil nil nil nil nil)
(start none insert-inherit t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil nil nil nil nil nil nil nil)
(start none insert-markers t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil nil nil nil nil nil nil nil)
(start none insert-char-n t (ok nil) t "---one two
three four
" 4 1 23 7 13 t nil nil nil nil nil nil nil nil)
(start none insert-char-zero t (ok nil) t "one two
three four
" 1 1 20 4 10 t nil nil nil nil nil nil nil nil)
(start none delete-forward t (ok nil) t "onthree four
" 1 1 14 3 4 t nil nil nil nil nil nil nil nil)
(start none delete-reversed t (ok nil) t "onthree four
" 1 1 14 3 4 t nil nil nil nil nil nil nil nil)
(start none delete-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t nil nil nil nil nil nil nil nil)
(start none delete-all t (ok nil) t "" 1 1 1 1 1 t nil nil nil nil nil nil nil nil)
(start none delete-markers t (ok nil) t "onehree four
" 1 1 14 4 4 t nil nil nil nil nil nil nil nil)
(start none delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 1 1 20 4 10 t nil nil nil nil nil nil nil nil)
(start none delete-char t (ok nil) t "e two
three four
" 1 1 18 2 8 t nil nil nil nil nil nil nil nil)
(start none delete-back t (error (beginning-of-buffer)) t "one two
three four
" 1 1 20 4 10 t nil nil nil nil nil nil nil nil)
(start both insert-string t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start both insert-multibyte t (ok nil) t "é漢one two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start both insert-char-object t (ok nil) t "zone two
three four
" 2 1 21 5 11 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21)))
(start both insert-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start both insert-two t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21) (b (2 2) 2 20 t "par-chn" 1 21) (a (2 3 0) 3 21 t "par-chn" 1 22)))
(start both insert-propertized t (ok nil) t "pqone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start both insert-inherit t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start both insert-markers t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start both insert-char-n t (ok nil) t "---one two
three four
" 4 1 23 7 13 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 4 0) 4 22 t "par-chn" 1 23)))
(start both insert-char-zero t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start both delete-forward t (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(start both delete-reversed t (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(start both delete-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start both delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 1 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(start both delete-markers t (ok nil) t "onehree four
" 1 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 1 19 t "par-chn" 1 20) (a (4 4 6) 1 13 t "par-chn" 1 14)))
(start both delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start both delete-char t (ok nil) t "e two
three four
" 1 1 18 2 8 t t t nil nil nil nil nil ((b (1 3) 1 19 t "par-chn" 1 20) (a (1 1 2) 1 17 t "par-chn" 1 18)))
(start both delete-back t (error (beginning-of-buffer)) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start first-change-all insert-string t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start first-change-all insert-multibyte t (ok nil) t "é漢one two
three four
" 3 1 22 6 12 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start first-change-all insert-char-object t (ok nil) t "zone two
three four
" 2 1 21 5 11 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21)))
(start first-change-all insert-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t t nil nil nil nil nil)
(start first-change-all insert-two t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21) (b (2 2) 2 20 t "par-chn" 1 21) (a (2 3 0) 3 21 t "par-chn" 1 22)))
(start first-change-all insert-propertized t (ok nil) t "pqone two
three four
" 3 1 22 6 12 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start first-change-all insert-inherit t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start first-change-all insert-markers t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start first-change-all insert-char-n t (ok nil) t "---one two
three four
" 4 1 23 7 13 t t t t nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 4 0) 4 22 t "par-chn" 1 23)))
(start first-change-all insert-char-zero t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t t nil nil nil nil nil)
(start first-change-all delete-forward t (ok nil) t "onthree four
" 1 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(start first-change-all delete-reversed t (ok nil) t "onthree four
" 1 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14)))
(start first-change-all delete-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t t nil nil nil nil nil)
(start first-change-all delete-all t (ok nil) t "" 1 1 1 1 1 t t t t nil nil nil nil ((b (1 20) 1 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(start first-change-all delete-markers t (ok nil) t "onehree four
" 1 1 14 4 4 t t t t nil nil nil nil ((b (4 10) 1 19 t "par-chn" 1 20) (a (4 4 6) 1 13 t "par-chn" 1 14)))
(start first-change-all delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 1 1 20 4 10 t t t t nil nil nil nil nil)
(start first-change-all delete-char t (ok nil) t "e two
three four
" 1 1 18 2 8 t t t t nil nil nil nil ((b (1 3) 1 19 t "par-chn" 1 20) (a (1 1 2) 1 17 t "par-chn" 1 18)))
(start first-change-all delete-back t (error (beginning-of-buffer)) t "one two
three four
" 1 1 20 4 10 t t t t nil nil nil nil nil)
(start before-inserts insert-string t (ok nil) t "xy<<one two
three four
" 3 1 24 8 14 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 3 0) 3 23 t "par-chn" 1 24)))
(start before-inserts insert-multibyte t (ok nil) t "é漢<<one two
three four
" 3 1 24 8 14 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 3 0) 3 23 t "par-chn" 1 24)))
(start before-inserts insert-char-object t (ok nil) t "z<<one two
three four
" 2 1 23 7 13 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 2 0) 2 22 t "par-chn" 1 23)))
(start before-inserts insert-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start before-inserts insert-two t (ok nil) t "<<xy<<one two
three four
" 5 1 26 10 16 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 2 0) 2 22 t "par-chn" 1 23) (i nil 4 24 t "par-chn" 1 25) (a (2 5 0) 5 25 t "par-chn" 1 26)))
(start before-inserts insert-propertized t (ok nil) t "pq<<one two
three four
" 3 1 24 8 14 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 3 0) 3 23 t "par-chn" 1 24)))
(start before-inserts insert-inherit t (ok nil) t "xy<<one two
three four
" 3 1 24 8 14 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 3 0) 3 23 t "par-chn" 1 24)))
(start before-inserts insert-markers t (ok nil) t "xy<<one two
three four
" 3 1 24 8 14 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 3 0) 3 23 t "par-chn" 1 24)))
(start before-inserts insert-char-n t (ok nil) t "---<<one two
three four
" 4 1 25 9 15 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 4 0) 4 24 t "par-chn" 1 25)))
(start before-inserts insert-char-zero t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start before-inserts delete-forward t (ok nil) t "<<onthree four
" 1 1 16 5 6 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (5 5 6) 1 15 t "par-chn" 1 16)))
(start before-inserts delete-reversed t (ok nil) t "<<onthree four
" 1 1 16 5 6 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (5 5 6) 1 15 t "par-chn" 1 16)))
(start before-inserts delete-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start before-inserts delete-all t (ok nil) t "r
" 1 1 3 1 1 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 1 19) 1 2 t "par-chn" 1 3)))
(start before-inserts delete-markers t (ok nil) t "<<onehree four
" 1 1 16 6 6 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (6 6 6) 1 15 t "par-chn" 1 16)))
(start before-inserts delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start before-inserts delete-char t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil ((i nil 1 21 t "par-chn" 1 22) (a (1 1 2) 1 19 t "par-chn" 1 20)))
(start before-inserts delete-back t (error (beginning-of-buffer)) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start overlay-hooks insert-string t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start overlay-hooks insert-multibyte t (ok nil) t "é漢one two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start overlay-hooks insert-char-object t (ok nil) t "zone two
three four
" 2 1 21 5 11 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21)))
(start overlay-hooks insert-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start overlay-hooks insert-two t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 2 0) 2 20 t "par-chn" 1 21) (b (2 2) 2 20 t "par-chn" 1 21) (a (2 3 0) 3 21 t "par-chn" 1 22)))
(start overlay-hooks insert-propertized t (ok nil) t "pqone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start overlay-hooks insert-inherit t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start overlay-hooks insert-markers t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 3 0) 3 21 t "par-chn" 1 22)))
(start overlay-hooks insert-char-n t (ok nil) t "---one two
three four
" 4 1 23 7 13 t t t nil nil nil nil nil ((b (1 1) 1 19 t "par-chn" 1 20) (a (1 4 0) 4 22 t "par-chn" 1 23)))
(start overlay-hooks insert-char-zero t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start overlay-hooks delete-forward t (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 1 19 t "par-chn" 1 20) (o (nil 3 9) 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14) (o (t 3 3 6) 1 13 t "par-chn" 1 14)))
(start overlay-hooks delete-reversed t (ok nil) t "onthree four
" 1 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 1 19 t "par-chn" 1 20) (o (nil 3 9) 1 19 t "par-chn" 1 20) (a (3 3 6) 1 13 t "par-chn" 1 14) (o (t 3 3 6) 1 13 t "par-chn" 1 14)))
(start overlay-hooks delete-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start overlay-hooks delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 1 19 t "par-chn" 1 20) (o (nil 1 20) 1 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1) (o (t 1 1 19) 1 0 t "par-chn" 1 1)))
(start overlay-hooks delete-markers t (ok nil) t "onehree four
" 1 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 1 19 t "par-chn" 1 20) (o (nil 4 10) 1 19 t "par-chn" 1 20) (a (4 4 6) 1 13 t "par-chn" 1 14) (o (t 4 4 6) 1 13 t "par-chn" 1 14)))
(start overlay-hooks delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start overlay-hooks delete-char t (ok nil) t "e two
three four
" 1 1 18 2 8 t t t nil nil nil nil nil ((b (1 3) 1 19 t "par-chn" 1 20) (o (nil 1 3) 1 19 t "par-chn" 1 20) (a (1 1 2) 1 17 t "par-chn" 1 18) (o (t 1 1 2) 1 17 t "par-chn" 1 18)))
(start overlay-hooks delete-back t (error (beginning-of-buffer)) t "one two
three four
" 1 1 20 4 10 t t t nil nil nil nil nil nil)
(start undo insert-string t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil t nil nil nil nil 1 ((a (1 3 0) 3 21 t "par-chn" 1 22)))
(start undo insert-multibyte t (ok nil) t "é漢one two
three four
" 3 1 22 6 12 t nil t nil nil nil nil 1 ((a (1 3 0) 3 21 t "par-chn" 1 22)))
(start undo insert-char-object t (ok nil) t "zone two
three four
" 2 1 21 5 11 t nil t nil nil nil nil 1 ((a (1 2 0) 2 20 t "par-chn" 1 21)))
(start undo insert-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t nil t nil nil nil nil 0 nil)
(start undo insert-two t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil t nil nil nil nil 1 ((a (1 2 0) 2 20 t "par-chn" 1 21) (a (2 3 0) 3 21 t "par-chn" 1 22)))
(start undo insert-propertized t (ok nil) t "pqone two
three four
" 3 1 22 6 12 t nil t nil nil nil nil 1 ((a (1 3 0) 3 21 t "par-chn" 1 22)))
(start undo insert-inherit t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil t nil nil nil nil 1 ((a (1 3 0) 3 21 t "par-chn" 1 22)))
(start undo insert-markers t (ok nil) t "xyone two
three four
" 3 1 22 6 12 t nil t nil nil nil nil 1 ((a (1 3 0) 3 21 t "par-chn" 1 22)))
(start undo insert-char-n t (ok nil) t "---one two
three four
" 4 1 23 7 13 t nil t nil nil nil nil 1 ((a (1 4 0) 4 22 t "par-chn" 1 23)))
(start undo insert-char-zero t (ok nil) t "one two
three four
" 1 1 20 4 10 t nil t nil nil nil nil 0 nil)
(start undo delete-forward t (ok nil) t "onthree four
" 1 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 1 13 t "par-chn" 1 14)))
(start undo delete-reversed t (ok nil) t "onthree four
" 1 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 1 13 t "par-chn" 1 14)))
(start undo delete-empty t (ok nil) t "one two
three four
" 1 1 20 4 10 t nil t nil nil nil nil 0 nil)
(start undo delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil 3 ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(start undo delete-markers t (ok nil) t "onehree four
" 1 1 14 4 4 t nil t nil nil nil nil 1 ((a (4 4 6) 1 13 t "par-chn" 1 14)))
(start undo delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 1 1 20 4 10 t nil t nil nil nil nil 0 nil)
(start undo delete-char t (ok nil) t "e two
three four
" 1 1 18 2 8 t nil t nil nil nil nil 1 ((a (1 1 2) 1 17 t "par-chn" 1 18)))
(start undo delete-back t (error (beginning-of-buffer)) t "one two
three four
" 1 1 20 4 10 t nil t nil nil nil nil 0 nil)
(end none insert-string t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-multibyte t (ok nil) t "one two
three four
é漢" 22 1 22 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-char-object t (ok nil) t "one two
three four
z" 21 1 21 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-two t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-propertized t (ok nil) t "one two
three four
pq" 22 1 22 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-inherit t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-markers t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-char-n t (ok nil) t "one two
three four
---" 23 1 23 4 10 t nil nil nil nil nil nil nil nil)
(end none insert-char-zero t (ok nil) t "one two
three four
" 20 1 20 4 10 t nil nil nil nil nil nil nil nil)
(end none delete-forward t (ok nil) t "onthree four
" 14 1 14 3 4 t nil nil nil nil nil nil nil nil)
(end none delete-reversed t (ok nil) t "onthree four
" 14 1 14 3 4 t nil nil nil nil nil nil nil nil)
(end none delete-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t nil nil nil nil nil nil nil nil)
(end none delete-all t (ok nil) t "" 1 1 1 1 1 t nil nil nil nil nil nil nil nil)
(end none delete-markers t (ok nil) t "onehree four
" 14 1 14 4 4 t nil nil nil nil nil nil nil nil)
(end none delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 20 1 20 4 10 t nil nil nil nil nil nil nil nil)
(end none delete-char t (error (end-of-buffer)) t "one two
three four
" 20 1 20 4 10 t nil nil nil nil nil nil nil nil)
(end none delete-back t (ok nil) t "one two
three fou" 18 1 18 4 10 t nil nil nil nil nil nil nil nil)
(end both insert-string t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end both insert-multibyte t (ok nil) t "one two
three four
é漢" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end both insert-char-object t (ok nil) t "one two
three four
z" 21 1 21 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 21 0) 21 20 t "par-chn" 1 21)))
(end both insert-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end both insert-two t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 21 0) 21 20 t "par-chn" 1 21) (b (21 21) 21 20 t "par-chn" 1 21) (a (21 22 0) 22 21 t "par-chn" 1 22)))
(end both insert-propertized t (ok nil) t "one two
three four
pq" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end both insert-inherit t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end both insert-markers t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end both insert-char-n t (ok nil) t "one two
three four
---" 23 1 23 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 23 0) 23 22 t "par-chn" 1 23)))
(end both insert-char-zero t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end both delete-forward t (ok nil) t "onthree four
" 14 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 20 19 t "par-chn" 1 20) (a (3 3 6) 14 13 t "par-chn" 1 14)))
(end both delete-reversed t (ok nil) t "onthree four
" 14 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 20 19 t "par-chn" 1 20) (a (3 3 6) 14 13 t "par-chn" 1 14)))
(end both delete-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end both delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 20 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(end both delete-markers t (ok nil) t "onehree four
" 14 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 20 19 t "par-chn" 1 20) (a (4 4 6) 14 13 t "par-chn" 1 14)))
(end both delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end both delete-char t (error (end-of-buffer)) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end both delete-back t (ok nil) t "one two
three fou" 18 1 18 4 10 t t t nil nil nil nil nil ((b (18 20) 20 19 t "par-chn" 1 20) (a (18 18 2) 18 17 t "par-chn" 1 18)))
(end first-change-all insert-string t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end first-change-all insert-multibyte t (ok nil) t "one two
three four
é漢" 22 1 22 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end first-change-all insert-char-object t (ok nil) t "one two
three four
z" 21 1 21 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 21 0) 21 20 t "par-chn" 1 21)))
(end first-change-all insert-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t t nil nil nil nil nil)
(end first-change-all insert-two t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 21 0) 21 20 t "par-chn" 1 21) (b (21 21) 21 20 t "par-chn" 1 21) (a (21 22 0) 22 21 t "par-chn" 1 22)))
(end first-change-all insert-propertized t (ok nil) t "one two
three four
pq" 22 1 22 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end first-change-all insert-inherit t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end first-change-all insert-markers t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end first-change-all insert-char-n t (ok nil) t "one two
three four
---" 23 1 23 4 10 t t t t nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 23 0) 23 22 t "par-chn" 1 23)))
(end first-change-all insert-char-zero t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t t nil nil nil nil nil)
(end first-change-all delete-forward t (ok nil) t "onthree four
" 14 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 20 19 t "par-chn" 1 20) (a (3 3 6) 14 13 t "par-chn" 1 14)))
(end first-change-all delete-reversed t (ok nil) t "onthree four
" 14 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 20 19 t "par-chn" 1 20) (a (3 3 6) 14 13 t "par-chn" 1 14)))
(end first-change-all delete-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t t nil nil nil nil nil)
(end first-change-all delete-all t (ok nil) t "" 1 1 1 1 1 t t t t nil nil nil nil ((b (1 20) 20 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(end first-change-all delete-markers t (ok nil) t "onehree four
" 14 1 14 4 4 t t t t nil nil nil nil ((b (4 10) 20 19 t "par-chn" 1 20) (a (4 4 6) 14 13 t "par-chn" 1 14)))
(end first-change-all delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 20 1 20 4 10 t t t t nil nil nil nil nil)
(end first-change-all delete-char t (error (end-of-buffer)) t "one two
three four
" 20 1 20 4 10 t t t t nil nil nil nil nil)
(end first-change-all delete-back t (ok nil) t "one two
three fou" 18 1 18 4 10 t t t t nil nil nil nil ((b (18 20) 20 19 t "par-chn" 1 20) (a (18 18 2) 18 17 t "par-chn" 1 18)))
(end before-inserts insert-string t (ok nil) t "<<one two
three four
xy" 24 1 24 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (20 24 0) 24 23 t "par-chn" 1 24)))
(end before-inserts insert-multibyte t (ok nil) t "<<one two
three four
é漢" 24 1 24 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (20 24 0) 24 23 t "par-chn" 1 24)))
(end before-inserts insert-char-object t (ok nil) t "<<one two
three four
z" 23 1 23 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (22 23 0) 23 22 t "par-chn" 1 23)))
(end before-inserts insert-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end before-inserts insert-two t (ok nil) t "<<<<one two
three four
xy" 26 1 26 8 14 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (20 23 0) 23 22 t "par-chn" 1 23) (i nil 25 24 t "par-chn" 1 25) (a (23 26 0) 26 25 t "par-chn" 1 26)))
(end before-inserts insert-propertized t (ok nil) t "<<one two
three four
pq" 24 1 24 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (20 24 0) 24 23 t "par-chn" 1 24)))
(end before-inserts insert-inherit t (ok nil) t "<<one two
three four
xy" 24 1 24 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (20 24 0) 24 23 t "par-chn" 1 24)))
(end before-inserts insert-markers t (ok nil) t "<<one two
three four
xy" 24 1 24 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (20 24 0) 24 23 t "par-chn" 1 24)))
(end before-inserts insert-char-n t (ok nil) t "<<one two
three four
---" 25 1 25 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (22 25 0) 25 24 t "par-chn" 1 25)))
(end before-inserts insert-char-zero t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end before-inserts delete-forward t (ok nil) t "<<onthree four
" 16 1 16 5 6 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (5 5 6) 16 15 t "par-chn" 1 16)))
(end before-inserts delete-reversed t (ok nil) t "<<onthree four
" 16 1 16 5 6 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (5 5 6) 16 15 t "par-chn" 1 16)))
(end before-inserts delete-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end before-inserts delete-all t (ok nil) t "r
" 3 1 3 1 1 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (1 1 19) 3 2 t "par-chn" 1 3)))
(end before-inserts delete-markers t (ok nil) t "<<onehree four
" 16 1 16 6 6 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (6 6 6) 16 15 t "par-chn" 1 16)))
(end before-inserts delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end before-inserts delete-char t (error (end-of-buffer)) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end before-inserts delete-back t (ok nil) t "<<one two
three fou" 20 1 20 6 12 t t t nil nil nil nil nil ((i nil 22 21 t "par-chn" 1 22) (a (20 20 2) 20 19 t "par-chn" 1 20)))
(end overlay-hooks insert-string t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end overlay-hooks insert-multibyte t (ok nil) t "one two
three four
é漢" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end overlay-hooks insert-char-object t (ok nil) t "one two
three four
z" 21 1 21 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 21 0) 21 20 t "par-chn" 1 21)))
(end overlay-hooks insert-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end overlay-hooks insert-two t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 21 0) 21 20 t "par-chn" 1 21) (b (21 21) 21 20 t "par-chn" 1 21) (a (21 22 0) 22 21 t "par-chn" 1 22)))
(end overlay-hooks insert-propertized t (ok nil) t "one two
three four
pq" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end overlay-hooks insert-inherit t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end overlay-hooks insert-markers t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 22 0) 22 21 t "par-chn" 1 22)))
(end overlay-hooks insert-char-n t (ok nil) t "one two
three four
---" 23 1 23 4 10 t t t nil nil nil nil nil ((b (20 20) 20 19 t "par-chn" 1 20) (a (20 23 0) 23 22 t "par-chn" 1 23)))
(end overlay-hooks insert-char-zero t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end overlay-hooks delete-forward t (ok nil) t "onthree four
" 14 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 20 19 t "par-chn" 1 20) (o (nil 3 9) 20 19 t "par-chn" 1 20) (a (3 3 6) 14 13 t "par-chn" 1 14) (o (t 3 3 6) 14 13 t "par-chn" 1 14)))
(end overlay-hooks delete-reversed t (ok nil) t "onthree four
" 14 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 20 19 t "par-chn" 1 20) (o (nil 3 9) 20 19 t "par-chn" 1 20) (a (3 3 6) 14 13 t "par-chn" 1 14) (o (t 3 3 6) 14 13 t "par-chn" 1 14)))
(end overlay-hooks delete-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end overlay-hooks delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 20 19 t "par-chn" 1 20) (o (nil 1 20) 20 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1) (o (t 1 1 19) 1 0 t "par-chn" 1 1)))
(end overlay-hooks delete-markers t (ok nil) t "onehree four
" 14 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 20 19 t "par-chn" 1 20) (o (nil 4 10) 20 19 t "par-chn" 1 20) (a (4 4 6) 14 13 t "par-chn" 1 14) (o (t 4 4 6) 14 13 t "par-chn" 1 14)))
(end overlay-hooks delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end overlay-hooks delete-char t (error (end-of-buffer)) t "one two
three four
" 20 1 20 4 10 t t t nil nil nil nil nil nil)
(end overlay-hooks delete-back t (ok nil) t "one two
three fou" 18 1 18 4 10 t t t nil nil nil nil nil ((b (18 20) 20 19 t "par-chn" 1 20) (a (18 18 2) 18 17 t "par-chn" 1 18)))
(end undo insert-string t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil t nil nil nil nil 1 ((a (20 22 0) 22 21 t "par-chn" 1 22)))
(end undo insert-multibyte t (ok nil) t "one two
three four
é漢" 22 1 22 4 10 t nil t nil nil nil nil 1 ((a (20 22 0) 22 21 t "par-chn" 1 22)))
(end undo insert-char-object t (ok nil) t "one two
three four
z" 21 1 21 4 10 t nil t nil nil nil nil 1 ((a (20 21 0) 21 20 t "par-chn" 1 21)))
(end undo insert-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t nil t nil nil nil nil 0 nil)
(end undo insert-two t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil t nil nil nil nil 1 ((a (20 21 0) 21 20 t "par-chn" 1 21) (a (21 22 0) 22 21 t "par-chn" 1 22)))
(end undo insert-propertized t (ok nil) t "one two
three four
pq" 22 1 22 4 10 t nil t nil nil nil nil 1 ((a (20 22 0) 22 21 t "par-chn" 1 22)))
(end undo insert-inherit t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil t nil nil nil nil 1 ((a (20 22 0) 22 21 t "par-chn" 1 22)))
(end undo insert-markers t (ok nil) t "one two
three four
xy" 22 1 22 4 10 t nil t nil nil nil nil 1 ((a (20 22 0) 22 21 t "par-chn" 1 22)))
(end undo insert-char-n t (ok nil) t "one two
three four
---" 23 1 23 4 10 t nil t nil nil nil nil 1 ((a (20 23 0) 23 22 t "par-chn" 1 23)))
(end undo insert-char-zero t (ok nil) t "one two
three four
" 20 1 20 4 10 t nil t nil nil nil nil 0 nil)
(end undo delete-forward t (ok nil) t "onthree four
" 14 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 14 13 t "par-chn" 1 14)))
(end undo delete-reversed t (ok nil) t "onthree four
" 14 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 14 13 t "par-chn" 1 14)))
(end undo delete-empty t (ok nil) t "one two
three four
" 20 1 20 4 10 t nil t nil nil nil nil 0 nil)
(end undo delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil 3 ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(end undo delete-markers t (ok nil) t "onehree four
" 14 1 14 4 4 t nil t nil nil nil nil 1 ((a (4 4 6) 14 13 t "par-chn" 1 14)))
(end undo delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 20 1 20 4 10 t nil t nil nil nil nil 0 nil)
(end undo delete-char t (error (end-of-buffer)) t "one two
three four
" 20 1 20 4 10 t nil t nil nil nil nil 0 nil)
(end undo delete-back t (ok nil) t "one two
three fou" 18 1 18 4 10 t nil t nil nil nil nil 1 ((a (18 18 2) 18 17 t "par-chn" 1 18)))
(narrowed none insert-string t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil nil nil nil nil nil nil nil)
(narrowed none insert-multibyte t (ok nil) t "ne é漢two
thr" 7 2 14 4 12 t nil nil nil nil nil nil nil nil)
(narrowed none insert-char-object t (ok nil) t "ne ztwo
thr" 6 2 13 4 11 t nil nil nil nil nil nil nil nil)
(narrowed none insert-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t nil nil nil nil nil nil nil nil)
(narrowed none insert-two t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil nil nil nil nil nil nil nil)
(narrowed none insert-propertized t (ok nil) t "ne pqtwo
thr" 7 2 14 4 12 t nil nil nil nil nil nil nil nil)
(narrowed none insert-inherit t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil nil nil nil nil nil nil nil)
(narrowed none insert-markers t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil nil nil nil nil nil nil nil)
(narrowed none insert-char-n t (ok nil) t "ne ---two
thr" 8 2 15 4 13 t nil nil nil nil nil nil nil nil)
(narrowed none insert-char-zero t (ok nil) t "ne two
thr" 5 2 12 4 10 t nil nil nil nil nil nil nil nil)
(narrowed none delete-forward t (ok nil) t "nthr" 3 2 6 3 4 t nil nil nil nil nil nil nil nil)
(narrowed none delete-reversed t (ok nil) t "nthr" 3 2 6 3 4 t nil nil nil nil nil nil nil nil)
(narrowed none delete-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t nil nil nil nil nil nil nil nil)
(narrowed none delete-all t (ok nil) t "" 2 2 2 2 2 t nil nil nil nil nil nil nil nil)
(narrowed none delete-markers t (ok nil) t "nehr" 4 2 6 4 4 t nil nil nil nil nil nil nil nil)
(narrowed none delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "ne two
thr" 5 2 12 4 10 t nil nil nil nil nil nil nil nil)
(narrowed none delete-char t (ok nil) t "ne o
thr" 5 2 10 4 8 t nil nil nil nil nil nil nil nil)
(narrowed none delete-back t (ok nil) t "ntwo
thr" 3 2 10 3 8 t nil nil nil nil nil nil nil nil)
(narrowed both insert-string t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed both insert-multibyte t (ok nil) t "ne é漢two
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed both insert-char-object t (ok nil) t "ne ztwo
thr" 6 2 13 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 6 0) 6 20 t "par-chn" 2 13)))
(narrowed both insert-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed both insert-two t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 6 0) 6 20 t "par-chn" 2 13) (b (6 6) 6 20 t "par-chn" 2 13) (a (6 7 0) 7 21 t "par-chn" 2 14)))
(narrowed both insert-propertized t (ok nil) t "ne pqtwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed both insert-inherit t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed both insert-markers t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed both insert-char-n t (ok nil) t "ne ---two
thr" 8 2 15 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 8 0) 8 22 t "par-chn" 2 15)))
(narrowed both insert-char-zero t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed both delete-forward t (ok nil) t "nthr" 3 2 6 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 2 12) (a (3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed both delete-reversed t (ok nil) t "nthr" 3 2 6 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 2 12) (a (3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed both delete-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed both delete-all t (ok nil) t "" 2 2 2 2 2 t t t nil nil nil nil nil ((b (2 12) 5 19 t "par-chn" 2 12) (a (2 2 10) 2 9 t "par-chn" 2 2)))
(narrowed both delete-markers t (ok nil) t "nehr" 4 2 6 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 2 12) (a (4 4 6) 4 13 t "par-chn" 2 6)))
(narrowed both delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed both delete-char t (ok nil) t "ne o
thr" 5 2 10 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 2 12) (a (5 5 2) 5 17 t "par-chn" 2 10)))
(narrowed both delete-back t (ok nil) t "ntwo
thr" 3 2 10 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 2 12) (a (3 3 2) 3 17 t "par-chn" 2 10)))
(narrowed first-change-all insert-string t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed first-change-all insert-multibyte t (ok nil) t "ne é漢two
thr" 7 2 14 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed first-change-all insert-char-object t (ok nil) t "ne ztwo
thr" 6 2 13 4 11 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 6 0) 6 20 t "par-chn" 2 13)))
(narrowed first-change-all insert-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t t nil nil nil nil nil)
(narrowed first-change-all insert-two t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 6 0) 6 20 t "par-chn" 2 13) (b (6 6) 6 20 t "par-chn" 2 13) (a (6 7 0) 7 21 t "par-chn" 2 14)))
(narrowed first-change-all insert-propertized t (ok nil) t "ne pqtwo
thr" 7 2 14 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed first-change-all insert-inherit t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed first-change-all insert-markers t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed first-change-all insert-char-n t (ok nil) t "ne ---two
thr" 8 2 15 4 13 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (a (5 8 0) 8 22 t "par-chn" 2 15)))
(narrowed first-change-all insert-char-zero t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t t nil nil nil nil nil)
(narrowed first-change-all delete-forward t (ok nil) t "nthr" 3 2 6 3 4 t t t t nil nil nil nil ((b (3 9) 5 19 t "par-chn" 2 12) (a (3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed first-change-all delete-reversed t (ok nil) t "nthr" 3 2 6 3 4 t t t t nil nil nil nil ((b (3 9) 5 19 t "par-chn" 2 12) (a (3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed first-change-all delete-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t t nil nil nil nil nil)
(narrowed first-change-all delete-all t (ok nil) t "" 2 2 2 2 2 t t t t nil nil nil nil ((b (2 12) 5 19 t "par-chn" 2 12) (a (2 2 10) 2 9 t "par-chn" 2 2)))
(narrowed first-change-all delete-markers t (ok nil) t "nehr" 4 2 6 4 4 t t t t nil nil nil nil ((b (4 10) 5 19 t "par-chn" 2 12) (a (4 4 6) 4 13 t "par-chn" 2 6)))
(narrowed first-change-all delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "ne two
thr" 5 2 12 4 10 t t t t nil nil nil nil nil)
(narrowed first-change-all delete-char t (ok nil) t "ne o
thr" 5 2 10 4 8 t t t t nil nil nil nil ((b (5 7) 5 19 t "par-chn" 2 12) (a (5 5 2) 5 17 t "par-chn" 2 10)))
(narrowed first-change-all delete-back t (ok nil) t "ntwo
thr" 3 2 10 3 8 t t t t nil nil nil nil ((b (3 5) 5 19 t "par-chn" 2 12) (a (3 3 2) 3 17 t "par-chn" 2 10)))
(narrowed before-inserts insert-string t (ok nil) t "<<ne xytwo
thr" 9 2 16 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 9 0) 9 23 t "par-chn" 2 16)))
(narrowed before-inserts insert-multibyte t (ok nil) t "<<ne é漢two
thr" 9 2 16 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 9 0) 9 23 t "par-chn" 2 16)))
(narrowed before-inserts insert-char-object t (ok nil) t "<<ne ztwo
thr" 8 2 15 6 13 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (7 8 0) 8 22 t "par-chn" 2 15)))
(narrowed before-inserts insert-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed before-inserts insert-two t (ok nil) t "<<<<ne xytwo
thr" 11 2 18 8 16 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 8 0) 8 22 t "par-chn" 2 15) (i nil 10 24 t "par-chn" 2 17) (a (8 11 0) 11 25 t "par-chn" 2 18)))
(narrowed before-inserts insert-propertized t (ok nil) t "<<ne pqtwo
thr" 9 2 16 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 9 0) 9 23 t "par-chn" 2 16)))
(narrowed before-inserts insert-inherit t (ok nil) t "<<ne xytwo
thr" 9 2 16 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 9 0) 9 23 t "par-chn" 2 16)))
(narrowed before-inserts insert-markers t (ok nil) t "<<ne xytwo
thr" 9 2 16 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 9 0) 9 23 t "par-chn" 2 16)))
(narrowed before-inserts insert-char-n t (ok nil) t "<<ne ---two
thr" 10 2 17 6 15 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (7 10 0) 10 24 t "par-chn" 2 17)))
(narrowed before-inserts insert-char-zero t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed before-inserts delete-forward t (ok nil) t "<<nthr" 5 2 8 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 5 6) 5 15 t "par-chn" 2 8)))
(narrowed before-inserts delete-reversed t (ok nil) t "<<nthr" 5 2 8 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 5 6) 5 15 t "par-chn" 2 8)))
(narrowed before-inserts delete-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed before-inserts delete-all t (ok nil) t "hr" 2 2 4 2 2 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (2 2 10) 2 11 t "par-chn" 2 4)))
(narrowed before-inserts delete-markers t (ok nil) t "<<nehr" 6 2 8 6 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (6 6 6) 6 15 t "par-chn" 2 8)))
(narrowed before-inserts delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed before-inserts delete-char t (ok nil) t "<<ne o
thr" 7 2 12 6 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (7 7 2) 7 19 t "par-chn" 2 12)))
(narrowed before-inserts delete-back t (ok nil) t "<<ntwo
thr" 5 2 12 5 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 2 14) (a (5 5 2) 5 19 t "par-chn" 2 12)))
(narrowed overlay-hooks insert-string t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14) (o (t 5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed overlay-hooks insert-multibyte t (ok nil) t "ne é漢two
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14) (o (t 5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed overlay-hooks insert-char-object t (ok nil) t "ne ztwo
thr" 6 2 13 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 6 0) 6 20 t "par-chn" 2 13) (o (t 5 6 0) 6 20 t "par-chn" 2 13)))
(narrowed overlay-hooks insert-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed overlay-hooks insert-two t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 6 0) 6 20 t "par-chn" 2 13) (o (t 5 6 0) 6 20 t "par-chn" 2 13) (b (6 6) 6 20 t "par-chn" 2 13) (o (nil 6 6) 6 20 t "par-chn" 2 13) (a (6 7 0) 7 21 t "par-chn" 2 14) (o (t 6 7 0) 7 21 t "par-chn" 2 14)))
(narrowed overlay-hooks insert-propertized t (ok nil) t "ne pqtwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14) (o (t 5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed overlay-hooks insert-inherit t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14) (o (t 5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed overlay-hooks insert-markers t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 7 0) 7 21 t "par-chn" 2 14) (o (t 5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed overlay-hooks insert-char-n t (ok nil) t "ne ---two
thr" 8 2 15 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 2 12) (o (nil 5 5) 5 19 t "par-chn" 2 12) (a (5 8 0) 8 22 t "par-chn" 2 15) (o (t 5 8 0) 8 22 t "par-chn" 2 15)))
(narrowed overlay-hooks insert-char-zero t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed overlay-hooks delete-forward t (ok nil) t "nthr" 3 2 6 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 2 12) (o (nil 3 9) 5 19 t "par-chn" 2 12) (a (3 3 6) 3 13 t "par-chn" 2 6) (o (t 3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed overlay-hooks delete-reversed t (ok nil) t "nthr" 3 2 6 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 2 12) (o (nil 3 9) 5 19 t "par-chn" 2 12) (a (3 3 6) 3 13 t "par-chn" 2 6) (o (t 3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed overlay-hooks delete-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed overlay-hooks delete-all t (ok nil) t "" 2 2 2 2 2 t t t nil nil nil nil nil ((b (2 12) 5 19 t "par-chn" 2 12) (o (nil 2 12) 5 19 t "par-chn" 2 12) (a (2 2 10) 2 9 t "par-chn" 2 2) (o (t 2 2 10) 2 9 t "par-chn" 2 2)))
(narrowed overlay-hooks delete-markers t (ok nil) t "nehr" 4 2 6 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 2 12) (o (nil 4 10) 5 19 t "par-chn" 2 12) (a (4 4 6) 4 13 t "par-chn" 2 6) (o (t 4 4 6) 4 13 t "par-chn" 2 6)))
(narrowed overlay-hooks delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "ne two
thr" 5 2 12 4 10 t t t nil nil nil nil nil nil)
(narrowed overlay-hooks delete-char t (ok nil) t "ne o
thr" 5 2 10 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 2 12) (o (nil 5 7) 5 19 t "par-chn" 2 12) (a (5 5 2) 5 17 t "par-chn" 2 10) (o (t 5 5 2) 5 17 t "par-chn" 2 10)))
(narrowed overlay-hooks delete-back t (ok nil) t "ntwo
thr" 3 2 10 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 2 12) (o (nil 3 5) 5 19 t "par-chn" 2 12) (a (3 3 2) 3 17 t "par-chn" 2 10) (o (t 3 3 2) 3 17 t "par-chn" 2 10)))
(narrowed undo insert-string t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed undo insert-multibyte t (ok nil) t "ne é漢two
thr" 7 2 14 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed undo insert-char-object t (ok nil) t "ne ztwo
thr" 6 2 13 4 11 t nil t nil nil nil nil 1 ((a (5 6 0) 6 20 t "par-chn" 2 13)))
(narrowed undo insert-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t nil t nil nil nil nil 0 nil)
(narrowed undo insert-two t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil t nil nil nil nil 1 ((a (5 6 0) 6 20 t "par-chn" 2 13) (a (6 7 0) 7 21 t "par-chn" 2 14)))
(narrowed undo insert-propertized t (ok nil) t "ne pqtwo
thr" 7 2 14 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed undo insert-inherit t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed undo insert-markers t (ok nil) t "ne xytwo
thr" 7 2 14 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 2 14)))
(narrowed undo insert-char-n t (ok nil) t "ne ---two
thr" 8 2 15 4 13 t nil t nil nil nil nil 1 ((a (5 8 0) 8 22 t "par-chn" 2 15)))
(narrowed undo insert-char-zero t (ok nil) t "ne two
thr" 5 2 12 4 10 t nil t nil nil nil nil 0 nil)
(narrowed undo delete-forward t (ok nil) t "nthr" 3 2 6 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed undo delete-reversed t (ok nil) t "nthr" 3 2 6 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 3 13 t "par-chn" 2 6)))
(narrowed undo delete-empty t (ok nil) t "ne two
thr" 5 2 12 4 10 t nil t nil nil nil nil 0 nil)
(narrowed undo delete-all t (ok nil) t "" 2 2 2 2 2 t nil t nil nil nil nil 3 ((a (2 2 10) 2 9 t "par-chn" 2 2)))
(narrowed undo delete-markers t (ok nil) t "nehr" 4 2 6 4 4 t nil t nil nil nil nil 1 ((a (4 4 6) 4 13 t "par-chn" 2 6)))
(narrowed undo delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "ne two
thr" 5 2 12 4 10 t nil t nil nil nil nil 0 nil)
(narrowed undo delete-char t (ok nil) t "ne o
thr" 5 2 10 4 8 t nil t nil nil nil nil 1 ((a (5 5 2) 5 17 t "par-chn" 2 10)))
(narrowed undo delete-back t (ok nil) t "ntwo
thr" 3 2 10 3 8 t nil t nil nil nil nil 2 ((a (3 3 2) 3 17 t "par-chn" 2 10)))
(unibyte none insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(unibyte none insert-multibyte t (ok nil) t "one ��\"two
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(unibyte none insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil nil nil nil nil nil nil nil)
(unibyte none insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(unibyte none insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(unibyte none insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(unibyte none insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(unibyte none insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil nil nil nil nil nil nil nil)
(unibyte none insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil nil nil nil nil nil nil nil)
(unibyte none insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(unibyte none delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil nil nil nil nil nil nil)
(unibyte none delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil nil nil nil nil nil nil nil)
(unibyte none delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(unibyte none delete-all t (ok nil) t "" 1 1 1 1 1 t nil nil nil nil nil nil nil nil)
(unibyte none delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil nil nil nil nil nil nil nil)
(unibyte none delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil nil nil nil nil nil nil nil)
(unibyte none delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil nil nil nil nil nil nil nil)
(unibyte none delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil nil nil nil nil nil nil nil)
(unibyte both insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte both insert-multibyte t (ok nil) t "one ��\"two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte both insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(unibyte both insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte both insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(unibyte both insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte both insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte both insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte both insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(unibyte both insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte both delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte both delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte both delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte both delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(unibyte both delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(unibyte both delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte both delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(unibyte both delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(unibyte first-change-all insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte first-change-all insert-multibyte t (ok nil) t "one ��\"two
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte first-change-all insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21)))
(unibyte first-change-all insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(unibyte first-change-all insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(unibyte first-change-all insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte first-change-all insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte first-change-all insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte first-change-all insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t t nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23)))
(unibyte first-change-all insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(unibyte first-change-all delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte first-change-all delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t t nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte first-change-all delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(unibyte first-change-all delete-all t (ok nil) t "" 1 1 1 1 1 t t t t nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1)))
(unibyte first-change-all delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t t nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14)))
(unibyte first-change-all delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t t nil nil nil nil nil)
(unibyte first-change-all delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t t nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18)))
(unibyte first-change-all delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t t nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18)))
(unibyte before-inserts insert-string t (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(unibyte before-inserts insert-multibyte t (ok nil) t "<<one ��\"two
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(unibyte before-inserts insert-char-object t (ok nil) t "<<one ztwo
three four
" 8 1 23 6 13 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 8 0) 8 22 t "par-chn" 1 23)))
(unibyte before-inserts insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte before-inserts insert-two t (ok nil) t "<<<<one xytwo
three four
" 11 1 26 8 16 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 8 0) 8 22 t "par-chn" 1 23) (i nil 10 24 t "par-chn" 1 25) (a (8 11 0) 11 25 t "par-chn" 1 26)))
(unibyte before-inserts insert-propertized t (ok nil) t "<<one pqtwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(unibyte before-inserts insert-inherit t (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(unibyte before-inserts insert-markers t (ok nil) t "<<one xytwo
three four
" 9 1 24 6 14 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 9 0) 9 23 t "par-chn" 1 24)))
(unibyte before-inserts insert-char-n t (ok nil) t "<<one ---two
three four
" 10 1 25 6 15 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 10 0) 10 24 t "par-chn" 1 25)))
(unibyte before-inserts insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte before-inserts delete-forward t (ok nil) t "<<onthree four
" 5 1 16 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 6) 5 15 t "par-chn" 1 16)))
(unibyte before-inserts delete-reversed t (ok nil) t "<<onthree four
" 5 1 16 5 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 6) 5 15 t "par-chn" 1 16)))
(unibyte before-inserts delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte before-inserts delete-all t (ok nil) t "r
" 1 1 3 1 1 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (1 1 19) 1 2 t "par-chn" 1 3)))
(unibyte before-inserts delete-markers t (ok nil) t "<<onehree four
" 6 1 16 6 6 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (6 6 6) 6 15 t "par-chn" 1 16)))
(unibyte before-inserts delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte before-inserts delete-char t (ok nil) t "<<one o
three four
" 7 1 20 6 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (7 7 2) 7 19 t "par-chn" 1 20)))
(unibyte before-inserts delete-back t (ok nil) t "<<ontwo
three four
" 5 1 20 5 10 t t t nil nil nil nil nil ((i nil 7 21 t "par-chn" 1 22) (a (5 5 2) 5 19 t "par-chn" 1 20)))
(unibyte overlay-hooks insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte overlay-hooks insert-multibyte t (ok nil) t "one ��\"two
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte overlay-hooks insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (o (t 5 6 0) 6 20 t "par-chn" 1 21)))
(unibyte overlay-hooks insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte overlay-hooks insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 6 0) 6 20 t "par-chn" 1 21) (o (t 5 6 0) 6 20 t "par-chn" 1 21) (b (6 6) 6 20 t "par-chn" 1 21) (o (nil 6 6) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22) (o (t 6 7 0) 7 21 t "par-chn" 1 22)))
(unibyte overlay-hooks insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte overlay-hooks insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte overlay-hooks insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 7 0) 7 21 t "par-chn" 1 22) (o (t 5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte overlay-hooks insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t t t nil nil nil nil nil ((b (5 5) 5 19 t "par-chn" 1 20) (o (nil 5 5) 5 19 t "par-chn" 1 20) (a (5 8 0) 8 22 t "par-chn" 1 23) (o (t 5 8 0) 8 22 t "par-chn" 1 23)))
(unibyte overlay-hooks insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte overlay-hooks delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (o (nil 3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14) (o (t 3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte overlay-hooks delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t t t nil nil nil nil nil ((b (3 9) 5 19 t "par-chn" 1 20) (o (nil 3 9) 5 19 t "par-chn" 1 20) (a (3 3 6) 3 13 t "par-chn" 1 14) (o (t 3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte overlay-hooks delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte overlay-hooks delete-all t (ok nil) t "" 1 1 1 1 1 t t t nil nil nil nil nil ((b (1 20) 5 19 t "par-chn" 1 20) (o (nil 1 20) 5 19 t "par-chn" 1 20) (a (1 1 19) 1 0 t "par-chn" 1 1) (o (t 1 1 19) 1 0 t "par-chn" 1 1)))
(unibyte overlay-hooks delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t t t nil nil nil nil nil ((b (4 10) 5 19 t "par-chn" 1 20) (o (nil 4 10) 5 19 t "par-chn" 1 20) (a (4 4 6) 4 13 t "par-chn" 1 14) (o (t 4 4 6) 4 13 t "par-chn" 1 14)))
(unibyte overlay-hooks delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t t t nil nil nil nil nil nil)
(unibyte overlay-hooks delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t t t nil nil nil nil nil ((b (5 7) 5 19 t "par-chn" 1 20) (o (nil 5 7) 5 19 t "par-chn" 1 20) (a (5 5 2) 5 17 t "par-chn" 1 18) (o (t 5 5 2) 5 17 t "par-chn" 1 18)))
(unibyte overlay-hooks delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t t t nil nil nil nil nil ((b (3 5) 5 19 t "par-chn" 1 20) (o (nil 3 5) 5 19 t "par-chn" 1 20) (a (3 3 2) 3 17 t "par-chn" 1 18) (o (t 3 3 2) 3 17 t "par-chn" 1 18)))
(unibyte undo insert-string t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte undo insert-multibyte t (ok nil) t "one ��\"two
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte undo insert-char-object t (ok nil) t "one ztwo
three four
" 6 1 21 4 11 t nil t nil nil nil nil 1 ((a (5 6 0) 6 20 t "par-chn" 1 21)))
(unibyte undo insert-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(unibyte undo insert-two t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 6 0) 6 20 t "par-chn" 1 21) (a (6 7 0) 7 21 t "par-chn" 1 22)))
(unibyte undo insert-propertized t (ok nil) t "one pqtwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte undo insert-inherit t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte undo insert-markers t (ok nil) t "one xytwo
three four
" 7 1 22 4 12 t nil t nil nil nil nil 1 ((a (5 7 0) 7 21 t "par-chn" 1 22)))
(unibyte undo insert-char-n t (ok nil) t "one ---two
three four
" 8 1 23 4 13 t nil t nil nil nil nil 1 ((a (5 8 0) 8 22 t "par-chn" 1 23)))
(unibyte undo insert-char-zero t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(unibyte undo delete-forward t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte undo delete-reversed t (ok nil) t "onthree four
" 3 1 14 3 4 t nil t nil nil nil nil 2 ((a (3 3 6) 3 13 t "par-chn" 1 14)))
(unibyte undo delete-empty t (ok nil) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(unibyte undo delete-all t (ok nil) t "" 1 1 1 1 1 t nil t nil nil nil nil 3 ((a (1 1 19) 1 0 t "par-chn" 1 1)))
(unibyte undo delete-markers t (ok nil) t "onehree four
" 4 1 14 4 4 t nil t nil nil nil nil 1 ((a (4 4 6) 4 13 t "par-chn" 1 14)))
(unibyte undo delete-out t (error (args-out-of-range #<buffer par-chn> 3 999)) t "one two
three four
" 5 1 20 4 10 t nil t nil nil nil nil 0 nil)
(unibyte undo delete-char t (ok nil) t "one o
three four
" 5 1 18 4 8 t nil t nil nil nil nil 1 ((a (5 5 2) 5 17 t "par-chn" 1 18)))
(unibyte undo delete-back t (ok nil) t "ontwo
three four
" 3 1 18 3 8 t nil t nil nil nil nil 2 ((a (3 3 2) 3 17 t "par-chn" 1 18)))
((delete-region 2 5) "ah" 2 (b a b a) ((2 5) (2 2 3) (2 5) (2 2 3)))
((insert "x") "abcxxdefgh" 6 (b a b a) ((4 4) (4 5 0) (5 5) (5 6 0)))
((delete-char 1) "abcfgh" 4 (b a b a) ((4 5) (4 4 1) (4 5) (4 4 1)))
((insert-char 121 2) "abcyyyydefgh" 8 (b a b a) ((4 4) (4 6 0) (6 6) (6 8 0)))
