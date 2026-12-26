;;; par-cxman4-define-abbrev-table.el --- Abbrev table macro parity -*- lexical-binding: t; -*-

(define-abbrev-table 'cxman4-abbrev-a nil)
(define-abbrev-table 'cxman4-abbrev-b '(("zz" "zeta" nil 0)))
(define-abbrev-table 'cxman4-abbrev-c nil :case-fixed t)
(prin1 (list (abbrev-table-p cxman4-abbrev-a)
             (abbrev-table-p cxman4-abbrev-b)
             (abbrev-table-p cxman4-abbrev-c)
             (abbrev-expansion "zz" cxman4-abbrev-b)))
(terpri)
