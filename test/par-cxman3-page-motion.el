;; -*- lexical-binding: t; -*-
(defun cxman3-page-motion-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (insert "one\n\f\ntwo\n\f\nthree")
  (goto-char 1)
  (let ((forward (list (forward-page) (point))))
    (let ((forward2 (list (forward-page 1) (point))))
      (let ((back (list (backward-page) (point))))
        (prin1 (list forward forward2 back
                     (cxman3-page-motion-probe (lambda () (forward-page 'bad)))
                     (cxman3-page-motion-probe (lambda () (backward-page 1 2)))
                     (cxman3-page-motion-probe (lambda () (forward-page 1 2)))))
        (terpri)))))
