;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "abcd")
  (put-text-property 2 4 'tag t)
  (let ((normal (previous-char-property-change 4)))
    (let ((edge (previous-char-property-change (point-min))))
      (prin1 (list normal edge
                   (condition-case e (previous-char-property-change nil) (error (cons 'error e)))
                   (condition-case e (previous-char-property-change 4 1 "bad") (error (cons 'error e)))))
      (terpri))))
