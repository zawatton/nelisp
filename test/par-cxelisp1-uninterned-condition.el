;;; par-cxelisp1-uninterned-condition.el --- condition-case gensyms -*- lexical-binding: t; -*-

(require 'generator)

(let ((var (make-symbol "cxelisp-condition")))
  (prin1
   (list 'uninterned-condition
         (eval
          (list 'condition-case var
                (list 'signal (list 'quote 'error) (list 'quote '(payload)))
                (list 'error var)))))
  (terpri))

(let ((sum 0))
  (iter-do (x (iter-make (iter-yield 2) (iter-yield 3)))
    (setq sum (+ sum x)))
  (prin1 (list 'iter-do-sum sum))
  (terpri))

(prin1
 (list 'iter-do-empty
       (iter-do (x (iter-make nil)) x)))
(terpri)
