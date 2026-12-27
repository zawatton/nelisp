pretty-nil "
nil
"
pretty-symbol "
hello
"
pretty-list "
(a b c)
"
pretty-nested "
(a (b (c d)) e)
"
pretty-vector "
[1 (a b) 3]
"
pretty-string "
\"a
 b\"
"
pretty-quote "
'(a b)
"
pretty-long "
(alpha beta gamma delta epsilon zeta eta theta)
"
expand-simple "
(+ 1 2)
"
expand-when "
(if t (progn (list 1 2)))
"
expand-case "
(cond ((eql x '1) one) (t other))
"
expand-let "
(let ((x 1))
  (+ x 2))
"
