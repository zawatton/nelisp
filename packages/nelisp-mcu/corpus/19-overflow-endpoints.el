;;; -*- lexical-binding: t; -*-
;; MCU-16 endpoints: -8192..8191; keep endpoint arithmetic within range.
(nelisp-mcu-print (list -8192 8191 (+ 8190 1) (- -8191 1)))
(nelisp-mcu-done)
