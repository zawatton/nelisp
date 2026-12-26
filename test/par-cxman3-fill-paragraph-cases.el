;;; -*- lexical-binding: t; -*-
(defun cxman3-fillp-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(prin1 (with-temp-buffer
         (let ((fill-column 14))
           (insert "alpha beta gamma delta")
           (list (fill-paragraph) (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer (list (fill-paragraph) (buffer-string))))
(terpri)
(prin1 (cxman3-fillp-capture (lambda () (fill-paragraph nil nil nil))))
(terpri)
