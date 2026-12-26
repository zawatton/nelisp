;; -*- lexical-binding: t -*-
(defmacro s (&rest b) `(princ (format "%S\n" (condition-case e (progn ,@b) (error (list (car e) (cadr e)))))))
(let ((h "a\377ø") (n (string-to-multibyte "\377")))
 (s (list (multibyte-string-p h) (multibyte-string-p n) (string-bytes h) (string-bytes n) (aref h 1) (aref n 0) (equal n (substring h 1 2)) (string= n (substring h 1 2)) (string-search n h) (string-search n (concat "a" n "ø")) (string-search n (concat "a" n)) )))
(s (nelisp--string-search-chars (string-to-multibyte "\377") "a\377ø" nil))
(s (nelisp--string-search-walk (string-to-multibyte "\377") "a\377ø" nil))
