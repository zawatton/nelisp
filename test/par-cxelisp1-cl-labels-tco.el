;;; -*- lexical-binding: t; -*-

(require 'cl-lib)
(defconst cx-cl-labels-tco-cases
  '((if (cl-labels ((f (n) (if (= n 0) 0 (f (1- n))))) (f 3)))
    (if-zero (cl-labels ((f (n) (if (<= n 0) n (f (1- n))))) (f 3)))
    (when (cl-labels ((f (n) (when (> n 0) (f (1- n))))) (f 3)))
    (cond (cl-labels ((f (n) (cond ((= n 0) 0) (t (f (1- n)))))) (f 3)))
    (progn (cl-labels ((f (n) (progn (setq n (1- n)) (f n)))) (f 3)))
    (and (cl-labels ((f (n) (and (> n 0) (f (1- n))))) (f 3)))
    (or (cl-labels ((f (n) (or (= n 0) (f (1- n))))) (f 3)))
    (nested-progn (cl-labels ((f (n) (if (= n 0) 0 (progn (f (1- n)))))) (f 3)))
    (non-tail-plus (cl-labels ((f (n) (+ 1 (f (1- n))))) (f 3)))
    (non-tail-list (cl-labels ((f (n) (list (f (1- n))))) (f 3)))))
(dolist (case cx-cl-labels-tco-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (list 'macroexpand (list 'quote (cadr case))))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
