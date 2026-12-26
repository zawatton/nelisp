;;; -*- lexical-binding: t; -*-
(defun cxman3-ni-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d))))))
(prin1 (with-temp-buffer
         (insert "x  ")
         (let ((indent-line-function (lambda () (insert "  "))))
           (newline-and-indent)
           (list (buffer-string) (point)))))
(terpri)
(prin1 (with-temp-buffer
         (insert "x")
         (goto-char (point-min))
         (list (newline-and-indent 0) (buffer-string) (point))))
(terpri)
(prin1 (cxman3-ni-capture (lambda () (newline-and-indent nil t))))
(terpri)
