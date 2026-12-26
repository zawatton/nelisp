;;; par-cxman2-function-special.el --- function special form calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'function-normal (functionp (function car)))) (terpri)
(prin1 (list 'function-edge (functionp (function (lambda (x) x))))) (terpri)
(prin1 (list 'function-wrong (cxman2-capture (lambda () (eval '(function car cdr)))))) (terpri)
