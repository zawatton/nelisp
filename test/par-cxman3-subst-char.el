;; -*- lexical-binding: t; -*-
(defun cxman3-subst-char-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(let ((normal (subst-char-in-string ?a ?z "aλa"))
      (edge (subst-char-in-string ?x ?y "abc")))
  (let ((inplace (let ((s (copy-sequence "banana")))
                   (list (subst-char-in-string ?a ?o s t) s))))
    (prin1 (list normal edge inplace
                 (cxman3-subst-char-probe (lambda () (subst-char-in-string 300 ?x "a")))
                 (cxman3-subst-char-probe (lambda () (subst-char-in-string ?a ?z 7)))
                 (cxman3-subst-char-probe (lambda () (subst-char-in-string ?a ?z "a" nil nil)))))
    (terpri)))
