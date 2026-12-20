(pcas-plain pcas-around) (nil nil nil)
(pcas-plain removed) nil
(pcas-plain pcas-around-cmd) (t t t)
(pcas-plain removed) nil
(pcas-cmd pcas-around) (t t t)
(pcas-cmd removed) t
(pcas-cmd pcas-around-cmd) (t t t)
(pcas-cmd removed) t
two t
alias t
one nil
auto (t nil t)
auto-advised (t nil t)
w-all ((1 pcas-v0 1 set nil) (2 pcas-v1 2 set nil) (1 pcas-v1 2 set nil) (1 pcas-v2 3 set nil) (1 pcas-v0 nil set nil) (2 pcas-v1 nil set nil) (1 pcas-v1 nil set nil) (1 pcas-v2 nil set nil) (1 pcas-v0 5 let nil) (1 pcas-v0 7 set nil) (1 pcas-v0 nil unlet nil))
w-one ((1 pcas-v0 1 set nil) (2 pcas-v1 2 set nil) (1 pcas-v2 3 set nil) (1 pcas-v0 nil set nil) (2 pcas-v1 nil set nil) (1 pcas-v2 nil set nil) (1 pcas-v0 5 let nil) (1 pcas-v0 7 set nil) (1 pcas-v0 nil unlet nil))
w-two ((1 pcas-v2 3 set nil) (1 pcas-v2 nil set nil))
w-again ((2 pcas-v0 1 set nil) (1 pcas-v2 3 set nil) (2 pcas-v0 nil set nil) (1 pcas-v2 nil set nil) (2 pcas-v0 5 let nil) (2 pcas-v0 7 set nil) (2 pcas-v0 nil unlet nil))
w-alias ((1 pcas-v2 9 set nil) (1 pcas-v2 nil set nil))
w-alias2 ((2 pcas-v2 9 set nil) (1 pcas-v2 9 set nil) (2 pcas-v2 nil set nil) (1 pcas-v2 nil set nil))
w-none (nil nil)
w-quit ((1 quit-flag nil set nil))
w-quit-off nil
copy ([] t t)
copy ([1] t nil)
copy ([1 "a" b 2.5 nil] t nil)
copy ([z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z z] t nil)
copy ("" t t)
copy ("abc" t nil)
copy ("日本語" t nil)
copy ((wrong-type-argument listp 2) nil nil)
copy ((1 2 3) t nil)
copy (nil t t)
copy (#&5"" t nil)
str (#("日本ab" 0 4 (face bold)) nil "日本ab" "日本xb" 4 8 t "a\351\377z" t nil nil nil)
str-prop ("日本ab" #("日本xb" 0 1 (face italic)))
fresh ([1 2] [9 2])
chartab (t 1 2 7)
bad (wrong-type-argument sequencep 5)
bad (wrong-type-argument sequencep a)
