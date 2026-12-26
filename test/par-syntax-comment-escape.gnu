(nil "{ // a \\
}
}")
(nil 1)
(nil 13)
11
11
(scan-error "Unbalanced parentheses" 12 1)
(-1 nil 1 nil nil nil -1 nil nil nil nil)
(nil "{ // a \\\\
}
}")
(nil 1)
(nil 14)
12
12
(scan-error "Unbalanced parentheses" 13 1)
(-1 nil 1 nil nil nil -1 nil nil nil nil)
(nil "{ /* a *\\/ b */ }")
(nil 1)
(nil 18)
18
18
1
(0 nil 1 nil nil nil 0 nil nil nil nil)
(nil "{ /* a \\*/ }
 */ }")
(nil 1)
(nil 19)
13
13
(scan-error "Unbalanced parentheses" 18 1)
(-1 nil 1 nil nil nil -1 nil nil nil nil)
(nil "// a \\")
(nil 7)
(nil 7)
7
7
nil
(0 nil nil nil t t 0 1 1 nil 9)
(nil "/* a \\")
(nil 7)
(nil 7)
7
7
nil
(0 nil nil nil t t 0 nil 1 nil 9)
(nil "/* \\*/ x */ y")
(t 7)
(nil 14)
nil
9
nil
(0 nil 13 nil nil nil 0 nil nil nil nil)
(nil "// b \\
c
 d")
(t 8)
(nil 12)
nil
9
nil
(0 nil 11 nil nil nil 0 nil nil nil nil)
(nil "{ /* a \\\\*/ }")
(nil 1)
(nil 14)
14
14
1
(0 nil 1 nil nil nil 0 nil nil nil nil)
(t 7)
(nil 11)
14
(t "{ // a \\
}
}")
(nil 1)
(nil 13)
13
13
1
(0 nil 1 nil nil nil 0 nil nil nil nil)
(t "{ // a \\\\
}
}")
(nil 1)
(nil 14)
12
12
(scan-error "Unbalanced parentheses" 13 1)
(-1 nil 1 nil nil nil -1 nil nil nil nil)
(t "{ /* a *\\/ b */ }")
(nil 1)
(nil 18)
18
18
1
(0 nil 1 nil nil nil 0 nil nil nil nil)
(t "{ /* a \\*/ }
 */ }")
(nil 1)
(nil 19)
19
19
1
(0 nil 1 nil nil nil 0 nil nil nil nil)
(t "// a \\")
(nil 7)
(nil 7)
7
7
nil
(0 nil nil nil t t 0 1 1 nil 9)
(t "/* a \\")
(nil 7)
(nil 7)
7
7
nil
(0 nil nil nil t t 0 nil 1 nil 9)
(t "/* \\*/ x */ y")
(t 12)
(nil 14)
nil
14
nil
(0 nil 13 nil nil nil 0 nil nil nil nil)
(t "// b \\
c
 d")
(t 10)
(nil 12)
nil
12
nil
(0 nil 11 nil nil nil 0 nil nil nil nil)
(t "{ /* a \\\\*/ }")
(nil 1)
(nil 14)
14
14
1
(0 nil 1 nil nil nil 0 nil nil nil nil)
(t 11)
(nil 11)
14
(error "End position is smaller than start position")
(args-out-of-range (1 9))
(args-out-of-range (0 2))
(0 nil nil nil nil nil 0 nil nil nil nil)
(0 nil nil nil nil nil 0 nil nil nil nil)
(error "End position is smaller than start position")
(wrong-type-argument integer-or-marker-p a)
(wrong-type-argument integer-or-marker-p a)
(error "End position is smaller than start position")
(error "Marker does not point anywhere")
(wrong-type-argument integer-or-marker-p 2.0)
(args-out-of-range (1 2))
(args-out-of-range (2 4))
(error "End position is smaller than start position")
("_" "w" "w" "w" "w")
("_" "w")
