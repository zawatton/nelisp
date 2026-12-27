;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "abcd")
  (put-text-property 2 4 'demo t)
  (prin1 (list (previous-single-property-change 4 'demo)
               (previous-single-property-change 2 'demo)
               (previous-single-property-change 1 'demo)
               (condition-case e (previous-single-property-change "x" 'demo)
                 (error (cons 'error e)))
               (condition-case e (previous-single-property-change 2)
                 (error (cons 'error e)))))
  (terpri))
