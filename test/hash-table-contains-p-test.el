;;; hash-table-contains-p-test.el --- coverage -*- lexical-binding: t; -*-

(require 'ert)

(defun cxman1-find-definition (form name)
  (cond ((and (consp form) (eq (car form) 'defun) (eq (cadr form) name)) form)
        ((consp form) (or (cxman1-find-definition (car form) name)
                          (cxman1-find-definition (cdr form) name)))))

(let ((source (expand-file-name "../scripts/nelisp-stdlib-prelude.el"
                                (file-name-directory (or load-file-name buffer-file-name)))))
  (with-temp-buffer
    (insert-file-contents source)
    (let (form found)
      (condition-case nil
          (while (not found)
            (setq form (read (current-buffer)))
            (setq found (cxman1-find-definition form 'hash-table-contains-p)))
        (end-of-file nil))
      (unless found (error "hash-table-contains-p definition not found"))
      (eval found))))

(ert-deftest hash-table-contains-p/present-and-nil-valued ()
  (let ((table (make-hash-table)))
    (puthash 'present nil table)
    (should (hash-table-contains-p 'present table))
    (should-not (hash-table-contains-p 'absent table))))

(ert-deftest hash-table-contains-p/rejects-non-table ()
  (should-error (hash-table-contains-p 'key nil) :type 'wrong-type-argument))

(provide 'hash-table-contains-p-test)
