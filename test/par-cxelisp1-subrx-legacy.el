;;; -*- lexical-binding: t; -*-
(require 'subr-x)
(defconst cx-subrx-legacy-cases
  '((if-bind . (if-let (x 5) (+ x 1) 'no))
    (if-nil . (if-let (x nil) x 'no))
    (if-multi . (if-let ((x 2) (y 3)) (+ x y) 'no))
    (if-test . (if-let ((_ 3) (x 4)) x 'no))
    (if-empty . (if-let nil 'yes 'no))
    (when-bind . (when-let (x 6) (+ x 2)))
    (when-nil . (when-let (x nil) 'yes))
    (when-multi . (when-let ((x 2) (y 3)) (+ x y)))
    (macro-if . (macroexpand '(if-let (x 5) x nil)))
    (macro-when . (macroexpand '(when-let (x 5) x)))))
(dolist (case cx-subrx-legacy-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
