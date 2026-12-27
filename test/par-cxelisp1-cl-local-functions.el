;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-localfn-cases
  '((flet-call . (cl-flet ((twice (x) (* x 2))) (twice 5)))
    (flet-exp . (macroexpand '(cl-flet ((f (x) (+ x 1))) (f 2))))
    (flet-func-exp . (cl-flet ((f (lambda (x) (+ x 3)))) (funcall #'f 4)))
    (flet-shadow . (let ((f (lambda (x) x))) (cl-flet ((f (x) (+ x 1))) (f 2))))
    (labels-rec . (cl-labels ((fact (n) (if (= n 0) 1 (* n (fact (1- n)))))) (fact 5)))
    (labels-mutual . (cl-labels ((evenp2 (n) (or (= n 0) (oddp2 (1- n)))) (oddp2 (n) (and (/= n 0) (evenp2 (1- n))))) (evenp2 8)))
    (labels-exp . (macroexpand '(cl-labels ((f (x) x)) (f 1))))
    (labels-return . (cl-labels ((f (x) (when x (cl-return-from f 7)) 2)) (f t)))
    (empty . (cl-flet nil (+ 1 2)))
    (compiled . (funcall (byte-compile (lambda () (cl-flet ((f (x) (+ x 2))) (f 4))))))
    (labels-compiled . (funcall (byte-compile (lambda () (cl-labels ((f (x) (+ x 2))) (f 4))))))
    (wrong . (cl-flet ((f (x) x)) (f)))))
(dolist (case cx-cl-localfn-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
