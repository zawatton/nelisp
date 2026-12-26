;;; par-cxman4-call-process.el --- Call process parity -*- lexical-binding: t; -*-

(prin1 (list (call-process "/bin/true" nil nil nil)
             (call-process "/bin/true")
             (condition-case err (call-process)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
(prin1 (list (process-file "/bin/true" nil nil nil)
             (process-file "/bin/true")
             (condition-case err (process-file)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
