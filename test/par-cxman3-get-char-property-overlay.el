;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "ab")
  (put-text-property 1 2 'demo 'text-value)
  (prin1 (list (get-char-property-and-overlay 1 'demo)
               (get-char-property-and-overlay 2 'demo)
               (get-char-property-and-overlay 1 'demo (current-buffer))
               (condition-case e (get-char-property-and-overlay "x" 'demo)
                 (error (cons 'error e)))
               (condition-case e (get-char-property-and-overlay 1)
                 (error (cons 'error e)))))
  (terpri))
