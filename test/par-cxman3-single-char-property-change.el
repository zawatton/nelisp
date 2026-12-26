;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "abcd")
  (put-text-property 2 4 'demo t)
  (prin1 (list (next-single-char-property-change 1 'demo)
               (next-single-char-property-change (point-max) 'demo)
               (previous-single-char-property-change 4 'demo)
               (previous-single-char-property-change 1 'demo)
               (condition-case e (next-single-char-property-change "x" 'demo)
                 (error (cons 'error e)))
               (condition-case e (previous-single-char-property-change 2)
                 (error (cons 'error e)))))
  (terpri))
