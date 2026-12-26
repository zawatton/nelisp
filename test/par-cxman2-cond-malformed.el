;;; par-cxman2-cond-malformed.el --- cond calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'cond-normal (cond ((= 1 1) 'yes)))) (terpri)
(prin1 (list 'cond-edge (cond))) (terpri)
(prin1 (list 'cond-wrong (cxman2-capture (lambda () (eval '(cond 3)))))) (terpri)
