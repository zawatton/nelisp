;;; -*- lexical-binding: t; -*-
(require 'subr-x)
(defconst cx-subrx-thread-cases
  '((first . (thread-first 5 (+ 2) (* 3)))
    (last . (thread-last '(1 2 3) (mapcar #'1+) length))
    (symbol . (thread-first 5 number-to-string string-to-number))
    (first-empty . (thread-first))
    (last-empty . (thread-last))
    (first-single . (thread-first (+ 4 1)))
    (last-single . (thread-last (+ 4 1)))
    (bare-symbol . (thread-first 5 1+))
    (macro-first . (macroexpand '(thread-first x (foo y) bar)))
    (macro-last . (macroexpand '(thread-last x (foo y) bar)))
    (compiled . (funcall (byte-compile (lambda () (thread-first 4 (+ 3) (* 2))))))
    (wrong . (thread-first 3 (car 1)))))
(dolist (case cx-subrx-thread-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
