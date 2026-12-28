;;; -*- lexical-binding: t; -*-
(prin1 (list (string-as-multibyte "abc")
             (string-as-multibyte "")
             (string-as-multibyte "λ")
             (condition-case e (string-as-multibyte 1)
               (error (cons 'error e)))))
(terpri)
