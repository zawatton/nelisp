;;; -*- lexical-binding: t; -*-
(prin1 (list (string-bytes "abc")
             (string-bytes "")
             (string-bytes "λ")
             (condition-case e (string-bytes 1)
               (error (cons 'error e)))) )
(terpri)
