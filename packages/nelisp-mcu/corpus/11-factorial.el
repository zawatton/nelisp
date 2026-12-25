;;; -*- lexical-binding: t; -*-
(defun fact (n) (if (<= n 1) 1 (* n (fact (- n 1)))))
(nelisp-mcu-print (fact 6))
(nelisp-mcu-done)
