;;; -*- lexical-binding: t; -*-
(let ((encoded (base64-encode-string "hello" t)))
  (prin1 (list encoded
               (base64-encode-string "")
               (condition-case e (base64-encode-string "λ" t)
                 (error (cons 'error e)))
               (base64-decode-string encoded)
               (condition-case e (base64-decode-string "%%%")
                 (error (cons 'error e)))
               (condition-case e (base64-encode-string 1)
                 (error (cons 'error e)))
               (condition-case e (base64-decode-string 1)
                 (error (cons 'error e))))))
(terpri)
