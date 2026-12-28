;;; par-cxman4-process-lines-ignore.el --- Ignored process status parity -*- lexical-binding: t; -*-

(prin1 (process-lines-ignore-status "sh" "-c" "printf cxman4; exit 1"))
(terpri)
(prin1 (process-lines-ignore-status "sh" "-c" "printf; exit 0"))
(terpri)
(prin1 (condition-case err (process-lines-ignore-status)
         (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d))))) )
(terpri)
