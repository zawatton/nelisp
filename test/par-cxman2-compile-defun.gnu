(compile-normal ("cxman2-cd" "(defun cxman2-cd (x) (+ x 2))"))
(compile-edge (nil "nilnil
"))
(compile-wrong (ERR wrong-number-of-arguments (compile-defun 2)))
