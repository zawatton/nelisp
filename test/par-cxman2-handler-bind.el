;;; par-cxman2-handler-bind.el --- handler-bind calls -*- lexical-binding: t; -*-
(defun cxman2-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'ERR (car err) (cdr err)))))
(prin1 (list 'handler-bind-normal (catch 'cxman2-handled (handler-bind ((error (lambda (err) (throw 'cxman2-handled (car err))))) (error "sample"))))) (terpri)
(prin1 (list 'handler-bind-edge (handler-bind nil (+ 1 2)))) (terpri)
(prin1 (list 'handler-bind-wrong (cxman2-capture (lambda () (eval '(handler-bind 17 3)))))) (terpri)
