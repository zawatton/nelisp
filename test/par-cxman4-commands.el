;;; par-cxman4-commands.el --- Command manual pure event parity -*- lexical-binding: t; -*-

(prin1 (list (event-modifiers ?a)
             (event-modifiers (event-convert-list '(control ?a)))
             (event-modifiers ?λ)
             (condition-case err (event-modifiers)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)

(prin1 (list (event-basic-type ?a)
             (event-basic-type (event-convert-list '(control ?a)))
             (event-basic-type ?λ)
             (condition-case err (event-basic-type)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)

(prin1 (list (insert-special-event '(sleep-event pre-sleep))
             (insert-special-event '(sleep-event post-wake))
             (condition-case err (insert-special-event)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
