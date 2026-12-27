;;; -*- lexical-binding: t; -*-
(prin1 (list (coding-system-change-eol-conversion 'utf-8 'dos)
             (coding-system-change-eol-conversion 'utf-8 'unix)
             (coding-system-change-eol-conversion 'utf-8 'mac)
             (condition-case e (coding-system-change-eol-conversion 'no-such-coding 'dos)
               (error (cons 'error e)))
             (condition-case e (coding-system-change-eol-conversion 'utf-8)
               (error (cons 'error e)))))
(terpri)
