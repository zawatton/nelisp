;;; -*- lexical-binding: t; -*-
(let ((x 10)) (let ((f (lambda (y) (+ x y)))) (setq x 12) (nelisp-mcu-print (funcall f 5))))
(nelisp-mcu-done)
