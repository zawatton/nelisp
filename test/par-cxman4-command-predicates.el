;;; par-cxman4-command-predicates.el --- Command metadata parity -*- lexical-binding: t; -*-

(prin1 (list (commandp 'forward-char) (commandp 'car)
             (commandp nil) (commandp "not-a-command")))
(terpri)
(prin1 (list (interactive-form 'forward-char)
             (interactive-form 'car)))
(terpri)
(prin1 (list (condition-case err (commandp)
               (error (list (car err) (cdr err))))
             (condition-case err (interactive-form nil nil)
               (error (list (car err) (cdr err))))))
(terpri)
