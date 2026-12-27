;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-subif-cases
  '((default . (cl-substitute-if 'x #'evenp '(1 2 4 3)))
    (vector . (cl-substitute-if 0 #'zerop [0 1 0]))
    (string . (cl-substitute-if ?x #'digit-char-p "a1b2"))
    (count . (cl-substitute-if 'x #'evenp '(2 4 6) :count 1))
    (key . (cl-substitute-if 'x #'evenp '((a . 1) (b . 2)) :key #'cdr))
    (start . (cl-substitute-if 'x #'evenp '(2 4 6) :start 1))
    (end . (cl-substitute-if 'x #'evenp '(2 4 6) :end 1))
    (from-end . (cl-substitute-if 'x #'evenp '(2 4 6) :count 1 :from-end t))
    (nil . (cl-substitute-if 'x #'evenp nil))
    (wrong . (cl-substitute-if 'x #'evenp 3))))
(dolist (case cx-cl-subif-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
