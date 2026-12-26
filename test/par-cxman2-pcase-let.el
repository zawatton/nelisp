;;; par-cxman2-pcase-let.el --- pcase-let calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'pcase-let-normal (pcase-let ((`(,x . ,y) '(3 . 4))) (+ x y)))) (terpri)
(prin1 (list 'pcase-let-edge (pcase-let nil 7))) (terpri)
(prin1 (list 'pcase-let-wrong (cxman2-capture (lambda () (eval '(pcase-let 17 7))))) ) (terpri)
