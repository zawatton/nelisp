;;; par-cxman1-seqgroup.el --- seq-group-by order and argument rows -*- lexical-binding: t; -*-

(prin1 (seq-group-by #'car '((a . 1) (b . 2) (a . 3)))) (terpri)
(prin1 (seq-group-by #'identity nil)) (terpri)
(prin1 (condition-case e (seq-group-by 7 '(a)) (error (cons (car e) (cdr e))))) (terpri)
