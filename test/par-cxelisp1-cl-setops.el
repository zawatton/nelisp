;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-setops-cases
  '((subset-yes . (cl-subsetp '(a b) '(b a c)))
    (subset-no . (cl-subsetp '(a d) '(a b)))
    (subset-empty . (cl-subsetp nil '(a)))
    (subset-empty2 . (cl-subsetp '(a) nil))
    (subset-test . (cl-subsetp '(1 2) '(2 3 1) :test #'=))
    (subset-key . (cl-subsetp '((a . 1)) '((x . 1) (y . 2)) :key #'cdr))
    (difference . (cl-set-difference '(a b c a) '(b d)))
    (difference-empty . (cl-set-difference '(a b) nil))
    (difference-test . (cl-set-difference '(1 2 3) '(2 4) :test #'=))
    (difference-not . (cl-set-difference '(1 2 3) '(2 4) :test-not #'=))
    (difference-key . (cl-set-difference '((a . 1) (b . 2)) '((x . 2)) :key #'cdr))
    (wrong . (cl-subsetp 3 '(a)))))
(dolist (case cx-cl-setops-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
