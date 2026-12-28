;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "abcd")
  (put-text-property 2 4 'demo t)
  (prin1 (list (next-char-property-change 1)
               (next-char-property-change 2)
               (next-char-property-change (point-max))
               (condition-case e (next-char-property-change "x")
                 (error (cons 'error e)))
               (condition-case e (next-char-property-change 1 2 3 4)
                 (error (cons 'error e)))))
  (terpri))
