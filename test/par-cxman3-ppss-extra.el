;; -*- lexical-binding: t; -*-
(defun cxman3-ppss-extra-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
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
