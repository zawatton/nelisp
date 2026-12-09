;;; -*- lexical-binding: t; -*-
(defun nelisp-comp-bench-fib (n)
  (if (< n 2)
      n
    (+ (nelisp-comp-bench-fib (- n 1))
       (nelisp-comp-bench-fib (- n 2)))))

(defun nelisp-comp-bench-sum (xs)
  (let ((sum 0))
    (while xs
      (setq sum (+ sum (car xs))
            xs (cdr xs)))
    sum))

(provide 'nelisp-comp-bench-fixture)
