;; -*- lexical-binding: t; -*-
(defun cxman3-translate-probe (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
(let ((table (make-string 128 0)))
  (dotimes (c 128) (aset table c c))
  (aset table ?a ?z)
  (with-temp-buffer
    (insert "abc")
    (let ((normal (list (translate-region 1 4 table) (buffer-string))))
      (let ((reversed (list (translate-region 4 1 table) (buffer-string))))
        (prin1 (list normal reversed
                     (cxman3-translate-probe (lambda () (translate-region 'bad 2 table)))
                     (cxman3-translate-probe (lambda () (translate-region 1 4 'bad)))
                     (cxman3-translate-probe (lambda () (translate-region 1 4 table 9)))))
        (terpri)))))
