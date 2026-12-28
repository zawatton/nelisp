;;; par-cxman4-process-execution.el --- Process output parity -*- lexical-binding: t; -*-

(prin1 (list (shell-command-to-string "printf 'cxman4\n'")
             (shell-command-to-string "")
             (condition-case err (shell-command-to-string)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
(prin1 (list (process-lines "printf" "cxman4")
             (process-lines "printf" "")
             (condition-case err (process-lines)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
