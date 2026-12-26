;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-seq2 '(nil () (a) (a b a) [a b a] "aba" "λaλ" (unibyte-string ?a ?b ?a) ((a . b) c) bad 42))
(dolist (x cx-cl-seq2)
  (dolist (op '(some every count find reduce))
    (prin1 (list op x
      (condition-case err
          (pcase op
            ('some (cl-some #'identity x))
            ('every (cl-every #'identity x))
            ('count (cl-count-if #'symbolp x))
            ('find (cl-find-if #'symbolp x))
            ('reduce (cl-reduce #'cons x :initial-value nil)))
        (error (list 'error err)))))
    (terpri)))
