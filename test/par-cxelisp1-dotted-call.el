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

(dolist (form '(((alpha . 1))
                ((alpha . beta))
                ((alpha beta . 1))
                ((alpha . "tail"))
                ((alpha . [tail]))
                ((alpha . (beta . 1)))
                ((alpha beta gamma . 1))
                ((nil . 1))))
  (condition-case err
      (eval form)
    (error (prin1 (list form (car err) (cadr err)))))
  (terpri))
