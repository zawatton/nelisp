;;; par-cxman4-help-arglist.el --- Help function arglist parity -*- lexical-binding: t; -*-

(prin1 (list (help-function-arglist 'car)
             (help-function-arglist 'identity)))
(terpri)
(prin1 (list (help-function-arglist 'car t)
             (help-function-arglist 'cxman4-unknown-function)))
(terpri)
(prin1 (list (condition-case err (help-function-arglist)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))
             (condition-case err (help-function-arglist 'car t nil)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
