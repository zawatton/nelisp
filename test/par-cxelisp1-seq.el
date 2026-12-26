;;; -*- lexical-binding: t; -*-
(require 'seq)
(defconst cx-seq-inputs
  '(nil () (a) (a b a) [a b a] "aba" "λaλ" (unibyte-string ?a ?b ?a)
    ((1 . 2) 3) bad 42))
(dolist (x cx-seq-inputs)
  (dolist (spec '((seq-uniq identity) (seq-filter symbolp)))
    (prin1 (list (car spec) x
                 (condition-case err
                     (if (eq (car spec) 'seq-uniq)
                         (seq-uniq x) (seq-filter (cadr spec) x))
                   (error (list 'error err)))))
    (terpri)))
