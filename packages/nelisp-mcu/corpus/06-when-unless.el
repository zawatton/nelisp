;;; -*- lexical-binding: t; -*-
(let ((x 2)) (when (< x 3) (setq x (+ x 5))) (unless (= x 0) (nelisp-mcu-print x)))
(nelisp-mcu-done)
