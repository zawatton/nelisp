;;; -*- lexical-binding: t; -*-
(prin1 (list (string-as-unibyte "abc")
             (string-as-unibyte "")
             (string-as-unibyte (string 233))
             (condition-case e (string-as-unibyte "λ")
               (error (cons 'error e)))
             (condition-case e (string-as-unibyte 1)
               (error (cons 'error e)))))
(terpri)
