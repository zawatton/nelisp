;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defun cx-flet-rec (n) (if (= n 0) 'global (cx-flet-rec (1- n))))
(defconst cx-cl-flet-scope-cases
  '((direct . (cl-flet ((cx-flet-rec (n) (if (= n 0) 'local (cx-flet-rec (1- n))))) (cx-flet-rec 1)))
    (function . (cl-flet ((f (x) (+ x 1))) (funcall #'f 3)))
    (nested . (cl-flet ((f (x) (+ x 1))) (cl-flet ((f (x) (+ x 2))) (f 3))))
    (shadow . (let ((f (lambda (x) (+ x 10)))) (cl-flet ((f (x) (+ x 1))) (f 2))))
    (list . (cl-flet ((f (x) (+ x 1))) (mapcar #'f '(1 2 3))))
    (expansion . (macroexpand '(cl-flet ((f (x) (+ x 1))) (f 2))))
    (nil-body . (cl-flet ((f (x) x))))
    (empty . (cl-flet nil (+ 1 2)))
    (wrong . (cl-flet ((f (x) x)) (f)))
    (global-after . (progn (cl-flet ((cx-flet-rec (n) 'local)) (cx-flet-rec 1)) (cx-flet-rec 0)))))
(dolist (case cx-cl-flet-scope-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
