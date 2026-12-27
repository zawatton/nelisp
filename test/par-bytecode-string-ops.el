;;; -*- lexical-binding: t -*-
;; The `string=' and `string<' byte ops take symbols, uninterned ones too.
(let* ((eq-op (make-byte-code 514 "\1\1\230\207" [] 4))
       (less-op (make-byte-code 514 "\1\1\231\207" [] 4))
       (u (make-symbol "a")))
  (dolist (pair (list (list 'a 'a) (list u 'a) (list 'a u) (list u "a")
                      (list u (make-symbol "b")) (list nil "nil") (list t "t")
                      (list "a" "b") (list 'b u)))
    (prin1 (list (apply eq-op pair) (apply less-op pair)))
    (terpri))
  (prin1 (condition-case e (funcall eq-op 1 "a") (error e)))
  (terpri))
