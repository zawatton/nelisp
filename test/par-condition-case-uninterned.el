;;; -*- lexical-binding: t -*-
;; `condition-case' binds an uninterned variable, in handlers and :success.
(define-error 'par-cc-end "end" 'error)
(dolist (name '("e" "zz"))
  (let ((v (make-symbol name)))
    (prin1 (list (eval (list 'condition-case v '(signal 'par-cc-end 5) (list 'par-cc-end v)) t)
                 (eval (list 'condition-case v '(car 1) (list 'error (list 'car v))))
                 (eval (list 'condition-case v 7 (list :success v)) t)))
    (terpri)))
