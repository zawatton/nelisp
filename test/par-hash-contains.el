;;; -*- lexical-binding: t; -*-
(let ((table (make-hash-table)))
  (puthash (intern "present") nil table)
  (princ (format "present %S missing %S\n"
                 (hash-table-contains-p (intern "present") table)
                 (hash-table-contains-p (intern "missing") table))))
