;; -*- lexical-binding: t; -*-
(defun cxman3-margin-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (insert "abc\ndef")
  (set-left-margin 1 4 3)
  (goto-char 2)
  (prin1 (list (current-left-margin)
               (cxman3-margin-capture (lambda () (set-left-margin "x" 4 2)))
               (cxman3-margin-capture (lambda () (current-left-margin 1)))))
  (terpri))
