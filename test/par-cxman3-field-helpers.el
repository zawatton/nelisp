;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "ab cd")
  (put-text-property 4 6 'field 'word)
  (let ((normal (field-string-no-properties 4))
        (edge (field-string-no-properties (point-min)))
        (deleted (progn (delete-field 4) (buffer-string))))
    (prin1 (list normal edge deleted
                 (condition-case e (field-string-no-properties "x")
                   (error (cons 'error e)))
                 (condition-case e (delete-field 1 2)
                   (error (cons 'error e)))))
    (terpri)))
