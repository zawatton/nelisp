example (progn '(declare (cxdef3-hint)) nil)
neighbor-leading-declaration (prog1 (defalias 'cxdef3-f #'(lambda nil t)) (function-put 'cxdef3-f 'lisp-indent-function 0))
neighbor-no-declaration (ignore)
error-nonfunction (invalid-function 17)
