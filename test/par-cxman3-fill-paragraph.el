;; -*- lexical-binding: t; -*-
(defun cxman3-fill-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(with-temp-buffer
  (insert "alpha beta gamma delta epsilon\n")
  (let ((fill-column 12)) (fill-paragraph))
  (let ((filled (buffer-string)))
    (goto-char (point-min))
    (prin1 (list filled (current-fill-column) (current-indentation)
                 (cxman3-fill-capture (lambda () (fill-region-as-paragraph 1)))
                 (cxman3-fill-capture (lambda () (fill-paragraph 1 2)))))
    (terpri)))
