;;; -*- lexical-binding: t; -*-
(prin1 (list (encode-char ?A 'ascii)
             (encode-char ?λ 'unicode)
             (encode-char ?λ 'ascii)
             (condition-case e (encode-char "A" 'ascii)
               (error (cons 'error e)))
             (condition-case e (encode-char ?A 'no-such-charset)
               (error (cons 'error e)))))
(terpri)
