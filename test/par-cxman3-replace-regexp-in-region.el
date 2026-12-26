;; -*- lexical-binding: t; -*-
(defun cxman3-rregion-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (insert "a λ aa")
  (let ((replaced (replace-regexp-in-region "a+" "X" 1 (point-max)))
        (text (buffer-string)))
    (prin1 (list replaced text
                 (cxman3-rregion-capture (lambda () (replace-regexp-in-region "(" "x")))
                 (cxman3-rregion-capture (lambda () (replace-regexp-in-region 7 "x")))
                 (cxman3-rregion-capture (lambda () (replace-regexp-in-region "a")))))
    (terpri)))
