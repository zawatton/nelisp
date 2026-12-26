(defmacro s (&rest b) `(princ (format "%S\n" (condition-case e (progn ,@b) (error (list (car e) (cadr e)))))))
(s (let ((n (string-to-unibyte "\377")) (h "a\377ø")) (list (multibyte-string-p h) (multibyte-string-p n)  (string-bytes (string-to-multibyte n)) (string-search n h) (nelisp--string-search-chars n h nil) (string-search (string-to-multibyte n) h))))
(s (symbol-function 'string-search))
