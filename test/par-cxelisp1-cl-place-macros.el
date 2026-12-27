;;; -*- lexical-binding: t; -*-
(require 'cl-lib)
(defconst cx-cl-place-cases
  '((rotate-symbols . (let ((a 1) (b 2) (c 3)) (list (cl-rotatef a b c) a b c)))
    (rotate-single . (let ((a 9)) (list (cl-rotatef a) a)))
    (rotate-empty . (cl-rotatef))
    (shift . (let ((a 1) (b 2) (c 3)) (list (cl-shiftf a b c) a b c)))
    (psetf-order . (let ((a 1) (b 2) (events nil)) (cl-psetf a (progn (push 'a events) b) b (progn (push 'b events) a)) (list a b (nreverse events))))
    (psetf-vector . (let ((v [1 2])) (cl-psetf (aref v 0) (aref v 1) (aref v 1) (aref v 0)) v))
    (psetf-empty . (cl-psetf))
    (macro-rotate . (macroexpand '(cl-rotatef a b)))
    (macro-shift . (macroexpand '(cl-shiftf a b c)))
    (macro-psetf . (macroexpand '(cl-psetf a b b a)))
    (compiled . (let ((fn (byte-compile (lambda () (let ((x 1) (y 2)) (cl-rotatef x y) (list x y)))))) (funcall fn)))))
(dolist (case cx-cl-place-cases)
  (condition-case err
      (princ (format "%S %S\n" (car case) (eval (cdr case))))
    (error (princ (format "%S (error %S %S)\n" (car case) (car err) (cdr err))))))
