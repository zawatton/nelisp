;;; par-cxman4-abbrev-symbol.el --- Abbrev symbol parity -*- lexical-binding: t; -*-
(let ((table (make-abbrev-table)))
  (define-abbrev table "cxm" "expanded")
  (dolist (form (list (list "cxm" table) (list "CXM" table)
                      (list "absent" table) (list nil table)
                      (list "cxm" table "extra") nil))
    (prin1 (condition-case err
               (let ((symbol (apply #'abbrev-symbol form)))
                 (and symbol (symbol-name symbol)))
             (error (list (car err) (cdr err)))))
    (terpri)))
