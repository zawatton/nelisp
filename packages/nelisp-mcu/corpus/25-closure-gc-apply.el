;;; -*- lexical-binding: t; -*-
(let ((keeper (let ((n 12)) (lambda (m) (+ n m)))) (i 0))
  (while (< i 40)
    (let ((junk i)) (lambda (m) (+ junk m)))
    (setq i (+ i 1)))
  (let ((args (list 30)))
    (nelisp-mcu-print (apply keeper args))))
(nelisp-mcu-done)
