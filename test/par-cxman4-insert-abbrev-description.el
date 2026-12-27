;;; par-cxman4-insert-abbrev-description.el --- Abbrev description parity -*- lexical-binding: t; -*-

(define-abbrev-table 'cxman4-description-table '(("zz" "zeta" nil 0)))
(define-abbrev-table 'cxman4-empty-description-table nil)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list (with-temp-buffer
         (insert-abbrev-table-description 'cxman4-description-table)
         (buffer-string))
       (with-temp-buffer
         (insert-abbrev-table-description 'cxman4-empty-description-table)
         (buffer-string))
       (cxman4-capture-call #'insert-abbrev-table-description 17)))
(terpri)
