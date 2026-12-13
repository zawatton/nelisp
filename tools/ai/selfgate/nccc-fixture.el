;;; nccc-fixture.el --- Condition-case loop without an error -*- lexical-binding: t; -*-

(defun nelisp-comp-bench-condition-loop (n)
  (let ((sum 0))
    (while (> n 0)
      (setq sum (condition-case nil (+ sum n)
                  (error -1)))
      (setq n (1- n)))
    sum))
