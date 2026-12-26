;;; par-cxman4-derived-parents.el --- Derived mode parent parity -*- lexical-binding: t; -*-

(prin1 (progn
         (derived-mode-set-parent 'cxman4-child 'text-mode)
         (derived-mode-all-parents 'cxman4-child)))
(terpri)
(prin1 (progn
         (derived-mode-add-parents 'cxman4-child '(prog-mode special-mode))
         (derived-mode-all-parents 'cxman4-child)))
(terpri)
(prin1 (list (condition-case err (derived-mode-set-parent)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))
             (condition-case err (derived-mode-add-parents 'cxman4-child)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))
             (condition-case err (derived-mode-all-parents 'cxman4-child nil)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
