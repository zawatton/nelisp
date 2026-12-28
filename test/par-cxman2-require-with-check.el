;;; par-cxman2-require-with-check.el --- require-with-check calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'require-check-normal (and (require-with-check 'cl-lib) t))) (terpri)
(prin1 (list 'require-check-edge (require-with-check 'cxman2-absent-feature nil t))) (terpri)
(prin1 (list 'require-check-wrong (cxman2-capture (lambda () (require-with-check 17))))) (terpri)
