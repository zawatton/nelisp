;;; par-cxman2-cond-star.el --- cond* calls -*- lexical-binding: t; -*-
(require 'cond-star)
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'cond-star-normal (cond* ((= 1 1) 'yes)))) (terpri)
(prin1 (list 'cond-star-edge (cond*))) (terpri)
(prin1 (list 'cond-star-wrong (cxman2-capture (lambda () (eval '(cond* 17)))))) (terpri)
