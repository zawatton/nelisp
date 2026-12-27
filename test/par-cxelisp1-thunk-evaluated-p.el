;;; par-cxelisp1-thunk-evaluated-p.el --- thunk-evaluated-p parity -*- lexical-binding: t; -*-
(require 'thunk)
(defun cxelisp-thunk-evaluated-call (delayed)
  (condition-case err (list 'ok (thunk-evaluated-p delayed))
    (error (list 'error (car err) (cdr err)))))
(dolist (value '(nil t 0 -1 :done "" "λ" (a b) (a . b) [1 nil] symbol 3.5))
  (prin1 (list value (cxelisp-thunk-evaluated-call
                      (lambda (&optional force) (if force value nil)))))
  (terpri))
