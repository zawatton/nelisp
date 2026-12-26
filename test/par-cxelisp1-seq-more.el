;;; -*- lexical-binding: t; -*-
(require 'seq)
(defconst cx-seq2-inputs
  '(nil () (a) (a b a) [a b a] "aba" "λaλ"
    (unibyte-string ?a ?b ?a) ((a . b) c) bad 42))
(dolist (x cx-seq2-inputs)
  (dolist (op '(map take drop empty))
    (prin1 (list op x
      (condition-case err
          (pcase op
            ('map (seq-map #'identity x))
            ('take (seq-take x 1))
            ('drop (seq-drop x 1))
            ('empty (seq-empty-p x)))
        (error (list 'error err)))))
    (terpri)))
