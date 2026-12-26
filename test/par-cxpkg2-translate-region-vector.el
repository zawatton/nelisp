;;; par-cxpkg2-translate-region-vector.el --- vector char translation -*- lexical-binding: t; -*-
(let ((table (make-char-table 'translation-table)))
  (set-char-table-range table ?à [97 768])
  (with-temp-buffer
    (insert "à")
    (translate-region-internal 1 (point-max) table)
    (prin1 (buffer-string))
    (terpri)))
