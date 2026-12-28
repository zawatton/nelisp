;;; par-cxman4-process-shell-command.el --- Shell process parity -*- lexical-binding: t; -*-

(prin1 (list (call-process-shell-command "printf cxman4" nil nil nil)
             (process-file-shell-command "printf cxman4" nil nil nil)))
(terpri)
(prin1 (list (call-process-shell-command "" nil nil nil)
             (process-file-shell-command "" nil nil nil)))
(terpri)
(prin1 (list (condition-case err (call-process-shell-command)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))
             (condition-case err (process-file-shell-command)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
