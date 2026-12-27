;;; -*- lexical-binding: t -*-
;; -0.0 is the identity of float addition: a sum of negative zeros keeps the sign.
(dolist (form '((+ -0.0) (+ -0.0 -0.0) (+ -0.0 -0.0 -0.0) (+ 0.0 -0.0)
                (+ -0.0 0) (+ 0 -0.0) (+ -0.0 1) (+ 1 -1 -0.0)
                (- -0.0) (- 0.0) (- -0.0 0) (- -0.0 -0.0) (- 0 0.0)
                (* -0.0) (* 0.0 -1) (max -0.0 0.0) (min 0.0 -0.0)
                (apply #'+ '(-0.0)) (funcall #'+ -0.0 -0.0)
                (+) (+ 1) (+ 1.5) (+ 1 2.0) (1+ -0.0) (1- -0.0)))
  (prin1 (list form (eval form t)))
  (terpri))
(let ((a -0.0))
  (prin1 (list (+ a) (+ a a) (funcall (byte-compile (lambda (x) (+ x))) a)
               (funcall (byte-compile (lambda (x) (+ x x))) a))))
(terpri)
