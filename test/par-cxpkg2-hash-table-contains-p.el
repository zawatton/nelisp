;; -*- lexical-binding: t; -*-
(let ((table (make-hash-table :test 'equal)))
  (puthash :foo t table)
  (prin1 (list (fboundp 'hash-table-contains-p)
               (and (fboundp 'hash-table-contains-p)
                    (hash-table-contains-p :foo table)))))
(terpri)
