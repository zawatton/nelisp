(symbol-name 'ab) "ab"
eval (symbol-name 'ab) "ab"
(symbol-name) (wrong-number-of-arguments 0)
eval (symbol-name) (wrong-number-of-arguments 0)
(symbol-name 'a 'b) (wrong-number-of-arguments 2)
eval (symbol-name 'a 'b) (wrong-number-of-arguments 2)
(symbol-name 3) (wrong-type-argument symbolp 3)
eval (symbol-name 3) (wrong-type-argument symbolp 3)
(string-to-number "12") 12
eval (string-to-number "12") 12
(string-to-number "1f" 16) 31
eval (string-to-number "1f" 16) 31
(string-to-number) (wrong-number-of-arguments 0)
eval (string-to-number) (wrong-number-of-arguments 0)
(string-to-number "1" 10 3) (wrong-number-of-arguments 3)
eval (string-to-number "1" 10 3) (wrong-number-of-arguments 3)
(list) nil
eval (list) nil
(list 1) (1)
eval (list 1) (1)
(list 1 2 3 4 5 6 7) (1 2 3 4 5 6 7)
eval (list 1 2 3 4 5 6 7) (1 2 3 4 5 6 7)
(concat) ""
eval (concat) ""
(concat "a" "b" "c" "d" "e") "abcde"
eval (concat "a" "b" "c" "d" "e") "abcde"
(vconcat [1] "a" '(2)) [1 97 2]
eval (vconcat [1] "a" '(2)) [1 97 2]
(nth 1 '(a b c)) b
eval (nth 1 '(a b c)) b
(nth 1) (wrong-number-of-arguments 1)
eval (nth 1) (wrong-number-of-arguments 1)
(memq 'b '(a b)) (b)
eval (memq 'b '(a b)) (b)
(assq 'b '((a . 1) (b . 2))) (b . 2)
eval (assq 'b '((a . 1) (b . 2))) (b . 2)
(reverse "abc") "cba"
eval (reverse "abc") "cba"
(upcase "abc") "ABC"
eval (upcase "abc") "ABC"
(make-string 3 120) "xxx"
eval (make-string 3 120) "xxx"
(make-string 3) (wrong-number-of-arguments 1)
eval (make-string 3) (wrong-number-of-arguments 1)
(number-to-string 42) "42"
eval (number-to-string 42) "42"
(run-hooks) nil
eval (run-hooks) nil
(run-hooks 'sc-hook) nil
eval (run-hooks 'sc-hook) nil
(run-hooks 'sc-hook 'sc-hook 'sc-var2) nil
eval (run-hooks 'sc-hook 'sc-hook 'sc-var2) nil
(run-hook-with-args 'sc-hook 1 2) nil
eval (run-hook-with-args 'sc-hook 1 2) nil
(run-hook-with-args) (wrong-number-of-arguments 0)
eval (run-hook-with-args) (wrong-number-of-arguments 0)
(mapcar #'symbol-name '(a b)) ("a" "b")
eval (mapcar #'symbol-name '(a b)) ("a" "b")
(mapcar #'upcase '("a" "b")) ("A" "B")
eval (mapcar #'upcase '("a" "b")) ("A" "B")
(mapcar #'nth '(1)) (wrong-number-of-arguments 1)
eval (mapcar #'nth '(1)) (wrong-number-of-arguments 1)
(funcall #'symbol-name 'z) "z"
eval (funcall #'symbol-name 'z) "z"
(funcall #'string-to-number "10" 2) 2
eval (funcall #'string-to-number "10" 2) 2
(funcall #'symbol-name) (wrong-number-of-arguments 0)
eval (funcall #'symbol-name) (wrong-number-of-arguments 0)
(apply #'list 1 2 '(3 4)) (1 2 3 4)
eval (apply #'list 1 2 '(3 4)) (1 2 3 4)
(apply #'concat '("x" "y")) "xy"
eval (apply #'concat '("x" "y")) "xy"
(apply #'nth '(0 (q))) q
eval (apply #'nth '(0 (q))) q
(apply #'upcase nil) (wrong-number-of-arguments 0)
eval (apply #'upcase nil) (wrong-number-of-arguments 0)
watch (6 ((set 0) (set 5) (set 6)))
plain ("x" "Y")
advised ("x" "Y")
removed ("x" "Y")
redefine ("Q" "Q" "Q" "Q")
frames (((run-hook-with-args . 4)))
gc (("ab" (1 2) 3.5))
throw 9
depth excessive-lisp-nesting
depth2 ok
gc-mapconcat ("<eee>-+<kl>" "<ddd>-+<kl>" "<ccc>-+<kl>" "<bbb>-+<kl>" "<aaa>-+<kl>")
gc-format ("ee|<mn>|(\"q\")" "dd|<mn>|(\"q\")" "cc|<mn>|(\"q\")" "bb|<mn>|(\"q\")" "aa|<mn>|(\"q\")")
gc-apply-format ("aa<1>bb" "aa<2>bb" "aa<3>bb")
