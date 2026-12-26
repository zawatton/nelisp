;; -*- lexical-binding: t -*-
(require 'generator)
(defun f2-ev (form &optional lexical) (condition-case e (eval form lexical) (error e)))
(let ((v (make-symbol "vv")))
  (princ (format "error-var %S\n" (f2-ev `(condition-case ,v (signal 'error '(1)) (error ,v)))))
  (princ (format "error-var-lex %S\n" (f2-ev `(condition-case ,v (signal 'error '(1)) (error ,v)) t)))
  (princ (format "success-var %S\n" (f2-ev `(condition-case ,v 5 (:success (1+ ,v)) (error ,v)))))
  (princ (format "nil-named %S\n" (let ((n (make-symbol "nil"))) (f2-ev `(condition-case ,n (signal 'error '(2)) (error ,n)))))))
(princ (format "iter-do %S\n" (let (r) (iter-do (x (funcall (iter-lambda () (iter-yield 1) (iter-yield 2)))) (push x r)) r)))
