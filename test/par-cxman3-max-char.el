;;; -*- lexical-binding: t; -*-
(prin1 (list (max-char)
             (condition-case e (max-char 1) (error (cons 'error e)))
             (condition-case e (max-char nil) (error (cons 'error e)))))
(terpri)
