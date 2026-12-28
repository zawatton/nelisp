;;; par-cxman4-commands.el --- Command manual pure event parity -*- lexical-binding: t; -*-

(prin1 (list (event-modifiers ?a)
             (event-modifiers (event-convert-list '(control ?a)))
             (event-modifiers ?λ)
             (condition-case err (event-modifiers)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)

(prin1 (list (event-basic-type ?a)
             (event-basic-type (event-convert-list '(control ?a)))
             (event-basic-type ?λ)
             (condition-case err (event-basic-type)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)

(prin1 (list (insert-special-event '(sleep-event pre-sleep))
             (insert-special-event '(sleep-event post-wake))
             (condition-case err (insert-special-event)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (functionp (car d)) (or (not (symbolp (car d))) (let ((f (indirect-function (car d)))) (or (and (fboundp 'native-comp-function-p) (native-comp-function-p f)) (and (fboundp 'subr-native-elisp-p) (subr-native-elisp-p f)))))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
