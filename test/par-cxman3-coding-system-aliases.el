;;; -*- lexical-binding: t; -*-
(prin1 (list (coding-system-aliases 'utf-8)
             (coding-system-aliases 'us-ascii)
             (condition-case e (coding-system-aliases 'no-such-coding)
               (error (cons 'error e)))
             (condition-case e (coding-system-aliases 1)
               (error (cons 'error e)))) )
(terpri)
