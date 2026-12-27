;;; par-cxelisp1-iter-close.el --- iter-close parity -*- lexical-binding: t; -*-
(require 'generator)
(defun cxelisp-iter-close-call (iterator)
  (let (received)
    (condition-case err
        (let ((result (iter-close (lambda (&rest args) (setq received args) iterator))))
          (list 'ok result received))
      (error (list 'error (car err) (cdr err) received)))))
(dolist (value '(nil t 0 -1 :closed "text" "λ" (a b) (a . b) [1 2] 3.5 symbol))
  (prin1 (list value (cxelisp-iter-close-call value)))
  (terpri))
