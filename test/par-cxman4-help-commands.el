;;; par-cxman4-help-commands.el --- Help command substitution -*- lexical-binding: t; -*-

(prin1 (substitute-command-keys "Next: \[forward-char]"))
(terpri)
(prin1 (list (substitute-command-keys "plain text")
             (substitute-command-keys "\<global-map>\[forward-char]")))
(terpri)
(prin1 (list (condition-case err (substitute-command-keys)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))
             (condition-case err (substitute-command-keys "x" t nil)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))) )
(terpri)
