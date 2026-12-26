;;; par-cxman4-process-environment.el --- Environment parity -*- lexical-binding: t; -*-

(prin1 (let ((process-environment (copy-sequence process-environment)))
         (setenv "NELISP_CXMAN4_TEST" "alpha")
         (list (list (getenv "NELISP_CXMAN4_TEST")
                     (getenv "NELISP_CXMAN4_TEST" nil)
                     (condition-case err (getenv "NELISP_CXMAN4_TEST" nil nil)
                       (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
               (list (setenv "NELISP_CXMAN4_TEST" "beta")
                     (progn (setenv "NELISP_CXMAN4_TEST" nil)
                            (getenv "NELISP_CXMAN4_TEST"))
                     (condition-case err (setenv)
                       (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))))
(terpri)
