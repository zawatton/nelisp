;;; -*- lexical-binding: t; -*-
(prin1 (list (coding-system-change-text-conversion 'utf-8 'iso-8859-1)
             (coding-system-change-text-conversion 'utf-8 nil)
             (coding-system-change-text-conversion 'utf-8 'utf-8)
             (condition-case e (coding-system-change-text-conversion 'no-such-coding 'utf-8)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (functionp (nth 1 e)) (or (not (symbolp (nth 1 e))) (let ((f (indirect-function (nth 1 e)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))
             (condition-case e (coding-system-change-text-conversion 'utf-8)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (functionp (nth 1 e)) (or (not (symbolp (nth 1 e))) (let ((f (indirect-function (nth 1 e)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))))
(terpri)
