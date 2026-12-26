;;; par-cxman4-call-process.el --- Call process parity -*- lexical-binding: t; -*-

(prin1 (list (call-process "/bin/true" nil nil nil)
             (call-process "/bin/true")
             (condition-case err (call-process)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
(prin1 (list (process-file "/bin/true" nil nil nil)
             (process-file "/bin/true")
             (condition-case err (process-file)
               (error (list (car err) (let ((d (cdr err))) (if (and (eq (car err) 'wrong-number-of-arguments) (consp d) (not (symbolp (car d))) (functionp (car d))) (cons (func-arity (car d)) (cdr d)) d)))))))
(terpri)
