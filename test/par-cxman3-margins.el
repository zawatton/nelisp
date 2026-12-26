;; -*- lexical-binding: t; -*-
(defun cxman3-margin-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (insert "abc\ndef")
  (set-left-margin 1 4 3)
  (goto-char 2)
  (prin1 (list (current-left-margin)
               (cxman3-margin-capture (lambda () (set-left-margin "x" 4 2)))
               (cxman3-margin-capture (lambda () (current-left-margin 1)))))
  (terpri))
