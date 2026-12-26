;;; -*- lexical-binding: t; -*-
(prin1 (list (check-coding-system 'utf-8)
             (check-coding-system 'us-ascii)
             (condition-case e (check-coding-system 'no-such-coding)
               (error (cons 'error e)))
             (condition-case e (check-coding-system nil)
               (error (cons 'error e)))) )
(terpri)
