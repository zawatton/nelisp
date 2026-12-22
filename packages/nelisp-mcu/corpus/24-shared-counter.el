;;; -*- lexical-binding: t; -*-
(let ((x 0) (inc nil) (get nil))
  (setq inc (lambda () (setq x (+ x 1))))
  (setq get (lambda () x))
  (funcall inc)
  (funcall inc)
  (nelisp-mcu-print (list (funcall get) (eq inc inc))))
(nelisp-mcu-done)
