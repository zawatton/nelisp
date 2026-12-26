;;; par-cxman4-help-arglist.el --- Help function arglist parity -*- lexical-binding: t; -*-

(prin1 (list (help-function-arglist 'car)
             (help-function-arglist 'identity)))
(terpri)
(prin1 (list (help-function-arglist 'car t)
             (help-function-arglist 'cxman4-unknown-function)))
(terpri)
(prin1 (list (condition-case err (help-function-arglist)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))
             (condition-case err (help-function-arglist 'car t nil)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
