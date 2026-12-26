;;; -*- lexical-binding: t; -*-
(prin1 (list (and (memq 'utf-8 (coding-system-list)) t)
             (and (memq 'utf-8 (coding-system-list t)) t)
             (and (memq 'utf-8 (find-coding-systems-for-charsets '(ascii))) t)
             (find-coding-systems-for-charsets nil)
             (condition-case e (coding-system-list t t) (error (cons 'error e)))
             (condition-case e (find-coding-systems-for-charsets "bad") (error (cons 'error e)))))
(terpri)
