;;; par-cxelisp1-dotted-call.el --- invalid improper function forms -*- lexical-binding: t; -*-
(require 'map)

(condition-case err
    (eval '((alpha . 1)))
  (error (prin1 (list 'eval (car err) (cadr err)))))
(terpri)

(condition-case err
    (eval '(map-put '((alpha . 1)) 'alpha 2))
  (error (prin1 (list 'map-put (car err) (cadr err)))))
(terpri)
