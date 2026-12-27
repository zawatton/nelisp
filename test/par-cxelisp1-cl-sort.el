;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-sort-cases
  '((list . (let* ((s (list 3 1 2)) (r (cl-sort s #'<))) (list r s (eq r s))))
    (list-key . (cl-sort '((a . 2) (b . 1)) #'< :key #'cdr))
    (stable . (cl-stable-sort '((a . 1) (b . 0) (c . 1)) (lambda (x y) (< (cdr x) (cdr y)))))
    (vector . (let* ((s [3 1 2]) (r (cl-sort s #'<))) (list r s (eq r s))))
    (string . (cl-sort "cba" #'<))
    (empty . (cl-sort nil #'<))
    (duplicates . (cl-sort '(2 1 2 1) #'<))
    (descending . (cl-sort '(1 3 2) #'>))
    (key-error . (cl-sort '((a . 1) (b . 2)) #'< :key #'car))
    (wrong-pred . (cl-sort '(1 2) 3))
    (wrong-seq . (cl-sort 3 #'<))))
(dolist (case cx-cl-sort-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
