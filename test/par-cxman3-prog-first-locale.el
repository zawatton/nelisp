;;; -*- lexical-binding: t; -*-
(prin1 (list (integerp (prog-first-column))
             (stringp (locale-info 'codeset))
             (null (locale-info 'not-an-item))
             (condition-case e (prog-first-column 1) (error (cons 'error e)))
             (condition-case e (locale-info 1 2) (error (cons 'error e)))))
(terpri)
