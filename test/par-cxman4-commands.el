;;; par-cxman4-commands.el --- Command manual pure event parity -*- lexical-binding: t; -*-

(prin1 (list (event-modifiers ?a)
             (event-modifiers (event-convert-list '(control ?a)))
             (event-modifiers ?λ)
             (condition-case err (event-modifiers)
               (error (list (car err) (cdr err))))))
(terpri)

(prin1 (list (event-basic-type ?a)
             (event-basic-type (event-convert-list '(control ?a)))
             (event-basic-type ?λ)
             (condition-case err (event-basic-type)
               (error (list (car err) (cdr err))))))
(terpri)
