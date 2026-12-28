;; -*- lexical-binding: t; -*-
(defun cxman3-substitute-capture (thunk)
  (condition-case err (funcall thunk) (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(string-match "\\(a\\)\\(b\\)" "xab")
(prin1 (list (match-substitute-replacement "<\\2\\1>" nil nil "xab")
             (match-substitute-replacement "\\&" t nil "xab")
             (cxman3-substitute-capture (lambda () (match-substitute-replacement 7)))
             (cxman3-substitute-capture (lambda () (match-substitute-replacement)))))
(terpri)
