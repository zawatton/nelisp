;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-search-cases
  '((list . (cl-search '(b c) '(a b c d)))
    (no-match . (cl-search '(x y) '(a b c)))
    (empty . (cl-search nil '(a b)))
    (empty-target . (cl-search '(a) nil))
    (vector . (cl-search [2 3] [1 2 3 4]))
    (string . (cl-search "bc" "abcd"))
    (from-end . (cl-search '(a) '(a b a) :from-end t))
    (ranges . (cl-search '(b) '(a b c b) :start1 0 :end1 1 :start2 2 :end2 4))
    (test-not . (cl-search '(x) '(a b x) :test-not #'eq))
    (wrong . (cl-search 3 '(a b)))))
(dolist (case cx-cl-search-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
