;;; -*- lexical-binding: t -*-
;; An atom starting with `.' and a digit is a float only if all of it is.
(dolist (s '(".0.a" ".0" ".0.b.1" "+.0a" "-.5.x" ".5e1" "-.5e-1" ".5e+INF" ".e1" ".5e" ".5x" "+.5" ".5)"))
  (let ((x (car (read-from-string s))))
    (prin1 (list s (type-of x) x))
    (terpri)))
