;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-remdup-cases
  '((default . (cl-remove-duplicates '(a b a c b)))
    (vector . (cl-remove-duplicates [1 2 1 3]))
    (string . (cl-remove-duplicates "abac"))
    (eq-test . (cl-remove-duplicates '((1) (1) (2)) :test #'eq))
    (equal-test . (cl-remove-duplicates '((1) (1) (2)) :test #'equal))
    (test-not . (cl-remove-duplicates '(1 2 3 1) :test-not #'/=))
    (key . (cl-remove-duplicates '((a . 1) (b . 1) (c . 2)) :key #'cdr))
    (start . (cl-remove-duplicates '(a b a c b) :start 2))
    (end . (cl-remove-duplicates '(a b a c b) :end 3))
    (range . (cl-remove-duplicates '(a b a c b) :start 1 :end 4))
    (from-end . (cl-remove-duplicates '(a b a c b) :from-end t))
    (empty . (cl-remove-duplicates nil))))
(dolist (case cx-cl-remdup-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
