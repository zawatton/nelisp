Warning (files): Missing ‘lexical-binding’ cookie in "/workspace/nelisp/test/par-cxelisp1-seq-map-indexed.el".
You can add one with ‘M-x elisp-enable-lexical-binding RET’.
See ‘(elisp)Selecting Lisp Dialect’ and ‘(elisp)Converting to Lexical Binding’
for more information.
(seq-map-indexed (lambda (x i) (list x i)) '(a b c)) => ((a 0) (b 1) (c 2))
(seq-map-indexed #'+ '(10 10 10)) => (10 11 12)
(seq-map-indexed #'list [x y]) => ((x 0) (y 1))
(seq-map-indexed #'list "ab") => ((97 0) (98 1))
(seq-map-indexed #'list "λa") => ((955 0) (97 1))
(seq-map-indexed #'list (unibyte-string 97 98)) => ((97 0) (98 1))
(seq-map-indexed #'list nil) => nil
(seq-map-indexed #'list '(a . b)) => (error (wrong-type-argument listp b))
(seq-map-indexed #'list 42) => (error (wrong-type-argument sequencep 42))
(seq-map-indexed (lambda (x i) (if (= i 1) nil x)) '(a b c)) => (a nil c)
(nil (ok nil))
('(a b) (ok ((a 0) (b 1))))
('(1 2 3) (ok (1 3 5)))
('[a b c] (ok ((0 a) (1 b) (2 c))))
('"abc" (ok ((97 0) (98 1) (99 2))))
('"λé" (ok ((955 0) (233 1))))
((unibyte-string 65 255) (ok ((65 0) (255 1))))
('[nil t] (ok ((nil 0) (t 1))))
('(a . b) (error wrong-type-argument (listp b)))
(17 (error wrong-type-argument (sequencep 17)))
('(a b) (error invalid-function (7)))
('[] (ok nil))
