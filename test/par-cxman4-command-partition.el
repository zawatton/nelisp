;;; par-cxman4-command-partition.el --- Command argument partition parity -*- lexical-binding: t; -*-

(prin1 (multiple-command-partition-arguments '("cmd") '("a" "b")))
(terpri)
(prin1 (multiple-command-partition-arguments '("cmd") nil))
(terpri)
(prin1 (condition-case err (multiple-command-partition-arguments)
         (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))) )
(terpri)
