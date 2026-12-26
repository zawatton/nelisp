;;; par-cxman4-expand-abbrev.el --- Abbrev expansion parity -*- lexical-binding: t; -*-

(require 'abbrev)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(define-abbrev-table 'cxman4-abbrev-table '(("bt" "boat" nil 0)))
(with-temp-buffer
  (setq local-abbrev-table cxman4-abbrev-table)
  (insert "bt")
  (expand-abbrev)
  (let ((normal (buffer-string)))
    (erase-buffer)
    (insert "x")
    (let ((edge (expand-abbrev)))
      (prin1 (list normal edge
                   (cxman4-capture-call #'expand-abbrev nil))))))
(terpri)
