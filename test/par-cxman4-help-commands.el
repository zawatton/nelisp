;;; par-cxman4-help-commands.el --- Help command substitution -*- lexical-binding: t; -*-

(prin1 (substitute-command-keys "Next: \[forward-char]"))
(terpri)
(prin1 (list (substitute-command-keys "plain text")
             (substitute-command-keys "\<global-map>\[forward-char]")))
(terpri)
(prin1 (list (condition-case err (substitute-command-keys)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))
             (condition-case err (substitute-command-keys "x" t nil)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))) )
(terpri)
