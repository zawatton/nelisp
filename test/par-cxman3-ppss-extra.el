;; -*- lexical-binding: t; -*-
(defun cxman3-ppss-extra-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(one (two) ; note\n three) tail")
  (let* ((state (syntax-ppss (point-max)))
         (open (syntax-ppss-toplevel-pos state)))
    (prin1 (list open
                 (syntax-ppss-context (syntax-ppss 5))
                 (cxman3-ppss-extra-capture (lambda () (syntax-ppss-toplevel-pos "x")))
                 (cxman3-ppss-extra-capture (lambda () (syntax-ppss-context nil)))
                 (cxman3-ppss-extra-capture (lambda () (syntax-ppss-toplevel-pos)))))
    (terpri)))
