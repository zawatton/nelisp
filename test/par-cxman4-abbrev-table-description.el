;;; par-cxman4-abbrev-table-description.el --- Description parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int)
             (not (fboundp 'insert-abbrev-table-description)))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../lisp/nelisp-stdlib-misc.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun abbrev--write ")
      (backward-char (length "(defun abbrev--write "))
      (dotimes (_ 4) (eval (read (current-buffer)))))))
(require 'abbrev)
(define-abbrev-table 'cxman4-description-table
  '(("zeta" "last" nil :count 2) ("alpha" "first" nil :count 1)))
(define-abbrev-table 'cxman4-empty-description-table nil)
(dolist (case '((cxman4-description-table nil)
                (cxman4-description-table t)
                (cxman4-empty-description-table nil)))
  (with-temp-buffer
    (prin1 (list (insert-abbrev-table-description (car case) (cadr case))
                 (buffer-string)))
    (terpri)))
(prin1 (condition-case err
           (insert-abbrev-table-description 'cxman4-description-table nil t)
         (error (list (car err) (cdr err)))))
(terpri)
(prin1 (condition-case err (insert-abbrev-table-description 'missing-cxman4-table)
         (error (list (car err) (cdr err)))))
(terpri)
