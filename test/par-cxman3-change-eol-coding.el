;;; -*- lexical-binding: t; -*-
(prin1 (list (coding-system-change-eol-conversion 'utf-8 'dos)
             (coding-system-change-eol-conversion 'utf-8 'unix)
             (coding-system-change-eol-conversion 'utf-8 'mac)
             (condition-case e (coding-system-change-eol-conversion 'no-such-coding 'dos)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (functionp (nth 1 e)) (or (not (symbolp (nth 1 e))) (let ((f (indirect-function (nth 1 e)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))
             (condition-case e (coding-system-change-eol-conversion 'utf-8)
               (error (cons 'error (if (and (eq (car e) 'wrong-number-of-arguments) (functionp (nth 1 e)) (or (not (symbolp (nth 1 e))) (let ((f (indirect-function (nth 1 e)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (list (car e) (func-arity (nth 1 e)) (nth 2 e)) e))))))
(terpri)
