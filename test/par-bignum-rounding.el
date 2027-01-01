;;; par-bignum-rounding.el --- rounding division of bignums  -*- lexical-binding: t; -*-
(let ((v (list (expt 7 90) (- (expt 7 60)) (1+ (expt 2 130)) (expt 2 62) (- (expt 2 61)) 3 -7 1.5e40 2.5)) (bt (byte-compile (lambda (f a b) (funcall f a b)))))
 (dolist (f '(floor ceiling truncate round mod % /)) (dolist (a v) (dolist (b v) (princ (format "%S %S %S %S\n" f a b (condition-case e (funcall bt f a b) (error e))))))))
