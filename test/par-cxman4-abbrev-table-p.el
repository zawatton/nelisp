;;; par-cxman4-abbrev-table-p.el --- Abbrev table predicate parity -*- lexical-binding: t; -*-
(prin1 (list (abbrev-table-p global-abbrev-table)
             (abbrev-table-p (make-abbrev-table))
             (abbrev-table-p nil)
             (abbrev-table-p [])
             (condition-case err (abbrev-table-p) (error (list (car err) (cdr err))))))
(terpri)
