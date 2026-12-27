;;; -*- lexical-binding: t; -*-
(prin1 (list (coding-system-change-text-conversion 'utf-8 'iso-8859-1)
             (coding-system-change-text-conversion 'utf-8 nil)
             (coding-system-change-text-conversion 'utf-8 'utf-8)
             (condition-case e (coding-system-change-text-conversion 'no-such-coding 'utf-8)
               (error (cons 'error e)))
             (condition-case e (coding-system-change-text-conversion 'utf-8)
               (error (cons 'error e)))))
(terpri)
