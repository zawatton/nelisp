;;; -*- lexical-binding: t; -*-
(defun cxman3-ni-capture (fn)
  (condition-case err (funcall fn)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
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
