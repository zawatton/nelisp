;;; par-cl-member-key.el --- Keyed CL membership used by EIEIO -*- lexical-binding: t; -*-

(require 'cl-seq)

(let* ((original (symbol-function 'car))
       (slots (list '(first . 1) '(wanted . 2) '(later . 3)))
       observed keys tail)
  (unwind-protect
      (progn
        ;; GNU's compiled list walk uses a car instruction.  The user
        ;; callback still uses the current Lisp function cell.
        (fset 'car (lambda (argument)
                     (when (eq argument slots) (setq observed t))
                     (funcall original argument)))
        (setq tail (cl-member 'wanted slots :key
                              (lambda (slot)
                                (push (car slot) keys)
                                (car slot)))))
    (fset 'car original))
  (prin1 (list 'slot-scan (eq tail (cdr slots)) (nreverse keys) observed))
  (terpri)
  (prin1 (list 'negated-test
               (cl-member 'first slots :key #'car :test-not #'eq)))
  (terpri)
  (prin1 (list 'declarations (function-get 'cl-member 'important-return-value)
               (function-get 'cl-member 'compiler-macro)))
  (terpri))
