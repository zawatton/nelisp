;;; -*- lexical-binding: t; -*-
(defun cxman3-fillp-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
(prin1 (with-temp-buffer
         (let ((fill-column 14))
           (insert "alpha beta gamma delta")
           (list (fill-paragraph) (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer (list (fill-paragraph) (buffer-string))))
(terpri)
(prin1 (cxman3-fillp-capture (lambda () (fill-paragraph nil nil nil))))
(terpri)
