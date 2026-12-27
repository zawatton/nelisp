;;; -*- lexical-binding: t; -*-
(with-temp-buffer
  (insert "ab")
  (let ((normal (add-face-text-property 1 2 'bold))
        (face (get-text-property 1 'face))
        (empty (add-face-text-property 2 2 'italic)))
    (prin1 (list normal face empty
                 (condition-case e (add-face-text-property "x" 2 'bold)
                   (error (cons 'error e)))
                 (condition-case e (add-face-text-property 1)
                   (error (cons 'error e)))))
    (terpri)))
