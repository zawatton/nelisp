;;; par-arity-subr-object.el --- arity errors name the subr -*- lexical-binding: t; -*-

;; funcall and apply of a primitive report #<subr NAME>, a direct call the
;; symbol, whether the primitive is native or written in Lisp.
(dolist (form '((abs) (abs 1 2) (apply 'abs nil) (funcall 'abs 1 2)
                (car) (funcall 'car) (apply 'car '(1 2))
                (funcall (symbol-function 'abs))
                (mapcar 'cons '(1))))
  (prin1 (cons form (condition-case err (list 'ok (eval form t)) (error err))))
  (terpri))
