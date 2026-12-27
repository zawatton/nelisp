;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-delete-if-cases
  '((head-remove . (let* ((xs (list 1 2 3)) (r (cl-delete-if #'evenp xs))) (list r xs (eq r xs))))
    (middle . (let* ((xs (list 1 2 3 4)) (r (cl-delete-if #'evenp xs))) (list r xs (eq r xs))))
    (no-remove . (let* ((xs (list 1 3)) (r (cl-delete-if #'evenp xs))) (list r xs (eq r xs))))
    (all-remove . (let* ((xs (list 2 4)) (r (cl-delete-if #'evenp xs))) (list r xs (eq r xs))))
    (vector . (let* ((xs [1 2 3]) (r (cl-delete-if #'evenp xs))) (list r xs (eq r xs))))
    (key . (cl-delete-if #'evenp '((a . 1) (b . 2)) :key #'cdr))
    (count . (cl-delete-if #'evenp '(2 4 1 6) :count 1))
    (start-end . (cl-delete-if #'evenp '(1 2 4 3) :start 1 :end 2))
    (count-zero . (cl-delete-if #'evenp '(2 4) :count 0))
    (wrong . (cl-delete-if #'evenp 3))))
(dolist (case cx-cl-delete-if-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
