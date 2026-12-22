;;; -*- lexical-binding: t; -*-
(let ((i 0) (sum 0)) (while (< i 6) (setq sum (+ sum i)) (setq i (+ i 1))) (nelisp-mcu-print sum))
(nelisp-mcu-done)
