;;; par-cxman2-while-let.el --- while-let calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'while-let-normal (let ((xs '(1 2 3)) (sum nil)) (while-let ((x (pop xs))) (push x sum)) (nreverse sum)))) (terpri)
(prin1 (list 'while-let-edge (while-let ((x nil)) x))) (terpri)
(prin1 (list 'while-let-wrong (cxman2-capture (lambda () (eval '(while-let 17)))))) (terpri)
