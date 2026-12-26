;;; par-cxman4-process-environment.el --- Environment parity -*- lexical-binding: t; -*-

(prin1 (let ((process-environment (copy-sequence process-environment)))
         (setenv "NELISP_CXMAN4_TEST" "alpha")
         (list (list (getenv "NELISP_CXMAN4_TEST")
                     (getenv "NELISP_CXMAN4_TEST" nil)
                     (condition-case err (getenv "NELISP_CXMAN4_TEST" nil nil)
                       (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))))
               (list (setenv "NELISP_CXMAN4_TEST" "beta")
                     (progn (setenv "NELISP_CXMAN4_TEST" nil)
                            (getenv "NELISP_CXMAN4_TEST"))
                     (condition-case err (setenv)
                       (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))))
(terpri)
