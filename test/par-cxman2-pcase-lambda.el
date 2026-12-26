;;; par-cxman2-pcase-lambda.el --- pcase-lambda calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'pcase-lambda-normal (funcall (pcase-lambda (`(a . ,x)) x) '(a . 3)))) (terpri)
(prin1 (list 'pcase-lambda-edge (funcall (pcase-lambda (x) x) nil))) (terpri)
(prin1 (list 'pcase-lambda-wrong (cxman2-capture (lambda () (funcall (pcase-lambda ((pred numberp)) 1) 'bad))))) (terpri)
