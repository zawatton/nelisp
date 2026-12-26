;;; par-cxman4-abbrev-expansion.el --- Abbrev expansion parity -*- lexical-binding: t; -*-
(let ((table (make-abbrev-table)))
  (define-abbrev table "cxm" "expanded")
  (dolist (form (list (list "cxm" table) (list "absent" table)
                      (list nil table) (list "cxm") (list "cxm" table "extra") nil))
    (prin1 (condition-case err (apply #'abbrev-expansion form)
             (error (list (car err) (cdr err)))))
    (terpri)))
