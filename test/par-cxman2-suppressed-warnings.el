;;; par-cxman2-suppressed-warnings.el --- suppressed warning calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'suppress-normal (with-suppressed-warnings nil (+ 1 2)))) (terpri)
(prin1 (list 'suppress-edge (with-suppressed-warnings nil))) (terpri)
(prin1 (list 'suppress-wrong (cxman2-capture (lambda () (eval '(with-suppressed-warnings))))) ) (terpri)
