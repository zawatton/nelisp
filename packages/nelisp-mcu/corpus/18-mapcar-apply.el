;;; -*- lexical-binding: t; -*-
(let ((f (lambda (x) (* x 2)))) (nelisp-mcu-print (list (mapcar f (list 2 3 4)) (apply '+ (list 4 5 6)))))
(nelisp-mcu-done)
