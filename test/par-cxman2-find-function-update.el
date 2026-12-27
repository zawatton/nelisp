;;; par-cxman2-find-function-update.el --- find function type updates -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'find-update-normal (find-function-update-type-alist 'cxman2-symbol 'defun 'cxman2-variable))) (terpri)
(prin1 (list 'find-update-edge (find-function-update-type-alist 'cxman2-symbol 'defvar nil))) (terpri)
(prin1 (list 'find-update-wrong (cxman2-capture (lambda () (find-function-update-type-alist 17 'defun 'cxman2-variable))))) (terpri)
