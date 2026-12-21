;;; -*- lexical-binding: t; -*-
(let ((xs (cons 1 (cons 2 (cons 3 nil))))) (nelisp-mcu-print (list (car xs) (cdr xs) (consp xs) (atom xs))))
(nelisp-mcu-done)
