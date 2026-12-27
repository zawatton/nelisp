;;; par-cxelisp1-iter-yield.el --- iter-yield parity -*- lexical-binding: t; -*-
(require 'generator)
(defun cxelisp-iter-yield-call (value)
  (condition-case err (list 'ok (iter-yield value))
    (error (list 'error (car err) (cdr err)))))
(dolist (value '(nil t 0 -1 3.5 :token "" "λ" (a b) (a . b) [1 nil] symbol))
  (prin1 (list value (cxelisp-iter-yield-call value)))
  (terpri))
