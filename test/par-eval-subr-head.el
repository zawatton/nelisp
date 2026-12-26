;;; -*- lexical-binding: t -*-
;; A function object in the head of a form is called, as GNU eval does.
(dolist (form (list (list (symbol-function 'car) ''(1 2))
                    (list (symbol-function '+) 1 2)
                    (list (symbol-function 'alist-get) ''a ''((a . 1)))
                    (list (symbol-function 'looking-at-p) "")
                    (list (let ((n 3)) (lambda (x) (+ x n))) 4)
                    (list '(lambda (x) (* x 2)) 5)))
  (prin1 (eval form t))
  (terpri))
