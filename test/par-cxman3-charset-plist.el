;;; -*- lexical-binding: t; -*-
(prin1 (list (length (charset-plist 'ascii))
             (charset-plist 'unicode)
             (condition-case e (charset-plist 'no-such-charset)
               (error (cons 'error e)))
             (condition-case e (charset-plist 1)
               (error (cons 'error e)))))
(terpri)
