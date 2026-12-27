;;; -*- lexical-binding: t; -*-
(require 'subr-x)
(defconst cx-subrx-blank-cases
  '((empty . (string-blank-p ""))
    (spaces . (string-blank-p "   "))
    (tabs . (string-blank-p "\t\r\n"))
    (text . (string-blank-p "x"))
    (space-text . (string-blank-p " x"))
    (unicode-space . (string-blank-p " "))
    (unibyte-space . (string-blank-p (string-make-unibyte " \t")))
    (nil . (string-blank-p nil))
    (vector . (string-blank-p [32 32]))
    (vertical-tab . (string-blank-p "\v"))))
(dolist (case cx-subrx-blank-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (cdr err) (car err))))))
