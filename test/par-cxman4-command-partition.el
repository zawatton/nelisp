;;; par-cxman4-command-partition.el --- Command argument partition parity -*- lexical-binding: t; -*-

(prin1 (multiple-command-partition-arguments '("cmd") '("a" "b")))
(terpri)
(prin1 (multiple-command-partition-arguments '("cmd") nil))
(terpri)
(prin1 (condition-case err (multiple-command-partition-arguments)
         (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))) )
(terpri)
