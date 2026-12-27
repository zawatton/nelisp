;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-nsubif-cases
  '((default . (let* ((s (list 1 2 4 3)) (r (cl-nsubstitute-if 'x #'evenp s))) (list r s (eq r s))))
    (count . (let* ((s (list 2 4 6)) (r (cl-nsubstitute-if 'x #'evenp s :count 1))) (list r s (eq r s))))
    (key . (cl-nsubstitute-if 'x #'evenp '((a . 1) (b . 2)) :key #'cdr))
    (start . (cl-nsubstitute-if 'x #'evenp '(2 4 6) :start 1))
    (end . (cl-nsubstitute-if 'x #'evenp '(2 4 6) :end 1))
    (from-end . (cl-nsubstitute-if 'x #'evenp '(2 4 6) :count 1 :from-end t))
    (vector . (let* ((s [0 1 0]) (r (cl-nsubstitute-if 9 #'zerop s))) (list r s (eq r s))))
    (string . (let* ((s (copy-sequence "a1b2")) (r (cl-nsubstitute-if ?x #'digit-char-p s))) (list r s (eq r s))))
    (nil . (cl-nsubstitute-if 'x #'evenp nil))
    (wrong . (cl-nsubstitute-if 'x #'evenp 3))))
(dolist (case cx-cl-nsubif-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
