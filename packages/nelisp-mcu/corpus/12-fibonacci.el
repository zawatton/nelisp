;;; -*- lexical-binding: t; -*-
(defun fib (n) (if (< n 2) n (+ (fib (- n 1)) (fib (- n 2)))))
(nelisp-mcu-print (fib 8))
(nelisp-mcu-done)
