;;; par-cxman4-process-shell-command.el --- Shell process parity -*- lexical-binding: t; -*-

(prin1 (list (call-process-shell-command "printf cxman4" nil nil nil)
             (process-file-shell-command "printf cxman4" nil nil nil)))
(terpri)
(prin1 (list (call-process-shell-command "" nil nil nil)
             (process-file-shell-command "" nil nil nil)))
(terpri)
(prin1 (list (condition-case err (call-process-shell-command)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))
             (condition-case err (process-file-shell-command)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
