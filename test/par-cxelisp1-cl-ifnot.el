;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-ifnot-cases
  '((find-default . (cl-find-if-not #'numberp '(1 x 2 y)))
    (find-nil . (cl-find-if-not #'numberp '(1 2)))
    (find-key . (cl-find-if-not #'evenp '((a . 2) (b . 3)) :key #'cdr))
    (find-range . (cl-find-if-not #'numberp '(1 2 x 3) :start 2 :end 4))
    (find-from-end . (cl-find-if-not #'numberp '(x 1 y) :from-end t))
    (count-default . (cl-count-if-not #'numberp '(1 x 2 y)))
    (count-key . (cl-count-if-not #'evenp '((a . 2) (b . 3) (c . 4)) :key #'cdr))
    (count-range . (cl-count-if-not #'numberp '(1 x 2 y) :start 1 :end 3))
    (count-empty . (cl-count-if-not #'numberp nil))
    (wrong . (cl-find-if-not #'numberp 5))))
(dolist (case cx-cl-ifnot-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
