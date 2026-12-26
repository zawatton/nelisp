;;; -*- lexical-binding: t; -*-
(prin1 (list (eq 1.0 1.0) (let ((a 1.0) (b (+ 0.5 0.5))) (eq a b)) (funcall (byte-compile (lambda (a b) (eq a b))) 1.0 (+ 0.5 0.5))))
(let ((p (start-process "x" nil "true"))) (prin1 p) (prin1 (list p)) (prin1 (condition-case e (signal 'wrong-type-argument (list 'a p)) (error e))) (princ (type-of p)) (prin1 (process-type p)))
(let ((p (make-pipe-process :name "y"))) (prin1 (list p)))
