;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-mismatch-cases
  '((equal-list . (cl-mismatch '(a b) '(a b)))
    (prefix . (cl-mismatch '(a b) '(a b c)))
    (value . (cl-mismatch '(a x c) '(a b c)))
    (vector . (cl-mismatch [a b c] [a b d]))
    (string . (cl-mismatch "abc" "abx"))
    (range . (cl-mismatch '(z a b) '(q a c) :start1 1 :start2 1))
    (from-end . (cl-mismatch '(a b x) '(a c x) :from-end t))
    (test . (cl-mismatch '(1 2) '(3 4) :test (lambda (a b) (= (% a 2) (% b 2)))))
    (empty . (cl-mismatch nil nil))
    (wrong . (cl-mismatch 3 '(a)))))
(dolist (case cx-cl-mismatch-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
