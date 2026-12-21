;;; -*- lexical-binding: t; -*-
;; MCU-16 add overflow: GNU result is 8192; firmware reports profile error.
(nelisp-mcu-print (+ 8191 1))
(nelisp-mcu-done)
