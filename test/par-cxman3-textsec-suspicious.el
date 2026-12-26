;;; -*- lexical-binding: t; -*-
(prin1 (list (textsec-suspicious-p "https://example.com" 'url)
             (textsec-suspicious-p "" 'url)
             (condition-case e (textsec-suspicious-p "x" 'bad-type)
               (error (cons 'error (cdr e))))))
(terpri)
