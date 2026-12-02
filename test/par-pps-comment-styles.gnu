
(c-mode "a /* c */ x" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 3) (0 nil t nil 3) (0 nil t nil 3) (0 nil t nil 3) (0 nil t nil 3) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(c-mode "  /* c */ int x;\n  y;" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 3) (0 nil t nil 3) (0 nil t nil 3) (0 nil t nil 3) (0 nil t nil 3) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(c-mode "/**/x" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 1) (0 nil t nil 1) (0 nil nil nil nil) (0 nil nil nil nil)))

(c-mode "/* a\n b */ // c\nd" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil t 1 12) (0 nil t 1 12) (0 nil t 1 12) (0 nil nil nil nil) (0 nil nil nil nil)))

(c-mode "x // a /* b\ny */" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil t 1 3) (0 nil t 1 3) (0 nil t 1 3) (0 nil t 1 3) (0 nil t 1 3) (0 nil t 1 3) (0 nil t 1 3) (0 nil t 1 3) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(c-mode "f(/* ) */ 1)" ((0 nil nil nil nil) (0 nil nil nil nil) (1 nil nil nil nil) (1 nil nil nil nil) (1 nil t nil 3) (1 nil t nil 3) (1 nil t nil 3) (1 nil t nil 3) (1 nil t nil 3) (1 nil nil nil nil) (1 nil nil nil nil) (1 nil nil nil nil) (0 nil nil nil nil)))

(c-mode "\"/*\" x" ((0 nil nil nil nil) (0 34 nil nil 1) (0 34 nil nil 1) (0 34 nil nil 1) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(c-mode "/* \" */ \"a\"" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil nil nil nil) (0 nil nil nil nil) (0 34 nil nil 9) (0 34 nil nil 9) (0 nil nil nil nil)))

(c++-mode "a // b\nc /* d */ e" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil t 1 3) (0 nil t 1 3) (0 nil t 1 3) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 10) (0 nil t nil 10) (0 nil t nil 10) (0 nil t nil 10) (0 nil t nil 10) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(c++-mode "/*/ x */ y" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil t nil 1) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(emacs-lisp-mode "(a ; b\n c)" ((0 nil nil nil nil) (1 nil nil nil nil) (1 nil nil nil nil) (1 nil nil nil nil) (1 nil t nil 4) (1 nil t nil 4) (1 nil t nil 4) (1 nil nil nil nil) (1 nil nil nil nil) (1 nil nil nil nil) (0 nil nil nil nil)))

(emacs-lisp-mode "#| x |# y" ((0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(emacs-lisp-mode "\"a;b\" ; c\n d" ((0 nil nil nil nil) (0 34 nil nil 1) (0 34 nil nil 1) (0 34 nil nil 1) (0 34 nil nil 1) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil t nil 7) (0 nil t nil 7) (0 nil t nil 7) (0 nil nil nil nil) (0 nil nil nil nil) (0 nil nil nil nil)))

(nested "a {- b {- c -} d -} e" ((0 nil nil nil) (0 nil nil nil) (0 nil nil nil) (1 nil nil nil) (0 1 nil 3) (0 1 nil 3) (0 1 nil 3) (0 1 nil 3) (0 1 nil 3) (0 2 nil 3) (0 2 nil 3) (0 2 nil 3) (0 2 nil 3) (0 2 nil 3) (0 1 nil 3) (0 1 nil 3) (0 1 nil 3) (0 1 nil 3) (0 1 nil 3) (0 nil nil nil) (0 nil nil nil) (0 nil nil nil)))

(nested "x -- y\nz" ((0 nil nil nil) (0 nil nil nil) (0 nil nil nil) (0 nil nil nil) (0 t nil 3) (0 t nil 3) (0 t nil 3) (0 nil nil nil) (0 nil nil nil)))

(nested "{- a -} -- b\nc" ((0 nil nil nil) (1 nil nil nil) (0 1 nil 1) (0 1 nil 1) (0 1 nil 1) (0 1 nil 1) (0 1 nil 1) (0 nil nil nil) (0 nil nil nil) (0 nil nil nil) (0 t nil 9) (0 t nil 9) (0 t nil 9) (0 nil nil nil) (0 nil nil nil)))
