;;; par-cxman4-process-execution.el --- Process output parity -*- lexical-binding: t; -*-

(prin1 (list (shell-command-to-string "printf 'cxman4\n'")
             (shell-command-to-string "")
             (condition-case err (shell-command-to-string)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
(prin1 (list (process-lines "printf" "cxman4")
             (process-lines "printf" "")
             (condition-case err (process-lines)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
