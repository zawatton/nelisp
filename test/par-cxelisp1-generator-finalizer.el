;;; par-cxelisp1-generator-finalizer.el --- generator cleanup parity -*- lexical-binding: t; -*-
(require 'generator)

(let ((got nil))
  (iter-do (x (iter-make (iter-yield-from (iter-make (iter-yield 7)))))
    (push x got))
  (prin1 (list 'yield-from (nreverse got)))
  (terpri))
