;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-seq-inputs
  '(nil () (a) (a b a) [a b a] "aba" "λaλ"
    (unibyte-string ?a ?b ?a) ((a . b) c) bad 42))
(dolist (x cx-cl-seq-inputs)
  (dolist (op '(subseq remove position))
    (prin1 (list op x
      (condition-case err
          (pcase op
            ('subseq (cl-subseq x 0))
            ('remove (cl-remove 'a x))
            ('position (cl-position 'a x)))
        (error (list 'error err)))))
    (terpri)))
