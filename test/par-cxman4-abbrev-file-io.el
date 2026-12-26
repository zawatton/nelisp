;;; par-cxman4-abbrev-file-io.el --- Abbrev file I/O parity -*- lexical-binding: t; -*-
(require 'abbrev)
(defvar cxman4-abbrev-table nil)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let* ((dir (make-temp-file "cxman4-abbrev-file-" t))
       (file (expand-file-name "abbrevs.el" dir))
       (abbrev-file-name file)
       (cxman4-abbrev-table (make-abbrev-table))
       (abbrev-table-name-list '(cxman4-abbrev-table)))
  (unwind-protect
      (progn
        (define-abbrev cxman4-abbrev-table "cx4" "expanded")
        (dolist (value
                 (list
                  (progn (write-abbrev-file file) (file-exists-p file))
                  (progn (write-abbrev-file "") (file-exists-p file))
                  (progn (quietly-read-abbrev-file file)
                         (equal (abbrev-expansion "cx4" cxman4-abbrev-table) "expanded"))
                  (condition-case err (quietly-read-abbrev-file (concat file ".missing"))
                    (error (car err)))
                  (cxman4-capture-call #'write-abbrev-file 42)
                  (cxman4-capture-call #'quietly-read-abbrev-file 42)))
          (prin1 value) (terpri)))
    (delete-directory dir t)))
