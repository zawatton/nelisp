;;; par-cxman4-call-process.el --- Call process parity -*- lexical-binding: t; -*-

(prin1 (list (call-process "/bin/true" nil nil nil)
             (call-process "/bin/true")
             (condition-case err (call-process)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
(prin1 (list (process-file "/bin/true" nil nil nil)
             (process-file "/bin/true")
             (condition-case err (process-file)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
