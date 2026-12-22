;;; -*- lexical-binding: t; -*-
(let ((keep (list 71 72 73)) (i 0))
  (while (< i 320) (cons i nil) (setq i (+ i 1)))
  (nelisp-mcu-print (list i keep (car keep))))
(nelisp-mcu-done)
