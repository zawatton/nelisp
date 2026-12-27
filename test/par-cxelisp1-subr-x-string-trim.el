;;; par-cxelisp1-subr-x-string-trim.el --- string-trim parity -*- lexical-binding: t; -*-
(require 'subr-x)
(dolist (form '((string-trim "") (string-trim "   abc 	
")
                (string-trim "abc") (string-trim "--abc++" "-+" "+-")
                (string-trim "xabcx" "x" "x") (string-trim "éabcé" "é" "é")
                (string-trim (unibyte-string 32 97 98 99 32))
                (string-trim "  a  b  ") (string-trim "abc" "z" "z")
                (string-trim nil) (string-trim 9) (string-trim "abc" "[")))
  (prin1 (list form (condition-case err (list 'ok (eval form t))
                       (error (list 'error (car err) (cdr err))))))
  (terpri))
