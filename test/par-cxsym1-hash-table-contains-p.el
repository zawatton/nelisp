;;; -*- lexical-binding: t; -*-
(load (expand-file-name "../tools/ai/symbol-census-load-current.el"
                        (file-name-directory load-file-name)) nil t)
(let ((table (make-hash-table)))
  (puthash (quote present) nil table)
  (prin1 (list (func-arity (quote hash-table-contains-p))
               (hash-table-contains-p (quote present) table)
               (hash-table-contains-p (quote absent) table)))
  (terpri))
