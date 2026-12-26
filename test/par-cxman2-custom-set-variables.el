;;; par-cxman2-custom-set-variables.el --- custom-set-variables calls -*- lexical-binding: t; -*-
(defvar cxman2-custom-set-normal 0)
(defvar cxman2-custom-set-edge 0)
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'custom-set-normal (progn (custom-set-variables '(cxman2-custom-set-normal 3 t)) (default-value 'cxman2-custom-set-normal)))) (terpri)
(prin1 (list 'custom-set-edge (progn (custom-set-variables '(cxman2-custom-set-edge nil)) (get 'cxman2-custom-set-edge 'customized-value)))) (terpri)
(prin1 (list 'custom-set-wrong (cxman2-capture (lambda () (custom-set-variables 17))))) (terpri)
