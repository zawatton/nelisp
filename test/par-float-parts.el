;;; par-float-parts.el --- frexp, ldexp, copysign, logb -*- lexical-binding: t; -*-

(defun par-float-parts--try (f &rest a) (princ (format "%S %S => %S\n" f a (condition-case e (apply f a) (error e)))))
(dolist (x (list 0.0 -0.0 1.0 -8.0 0.1 3 0 -5 1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN 5e-324 -2.5e-310 2.2250738585072014e-308 1.7976931348623157e308 (ash 1 70))) (par-float-parts--try 'frexp x) (par-float-parts--try 'logb x))
(dolist (a '((1.0 2) (1.5 -3) (-0.0 5) (1.0 1023) (1.0 1024) (1.0 -1074) (1.0 -1075) (3.0 -1075) (5e-324 2000) (1e308 -2000) (1.0 100000000) (1.0 -100000000) (0.0 100000) (1.0e+INF -5000) (3 2) (1.0 1.5) (1.7976931348623157e308 -2098))) (par-float-parts--try 'ldexp (car a) (cadr a)))
(dolist (a '((1.0 -2.0) (-1.0 2.0) (1.0 -0.0) (0.0 -1.0) (1.0 0.0e+NaN) (1.0 -0.0e+NaN) (0.0e+NaN -1.0) (1.0e+INF -1.0) (1 2.0) (1.0 2))) (par-float-parts--try 'copysign (car a) (cadr a)))
(par-float-parts--try 'logb "x")
