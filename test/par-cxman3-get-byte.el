;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "Aλ")
  (prin1 (list (get-byte 1)
               (condition-case e (get-byte 2) (error (cons 'error e)))
               (condition-case e (get-byte 0 "λ") (error (cons 'error e)))
               (condition-case e (get-byte "bad" "abc") (error (cons 'error e)))
               (condition-case e (get-byte 1 2) (error (cons 'error e)))))
  (terpri))
