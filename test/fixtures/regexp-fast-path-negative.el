;;; regexp-fast-path-negative.el --- Inject stale state into regexp parity -*- lexical-binding: t; -*-

;; In a fresh NeLisp dump, load this file and call
;; (regexp-fast-path-negative-run FAULT PATH-TO-PAR-ROW). Compare its output
;; with par-regexp-fast-path-state.gnu. Each fault should change the row
;; named by the case in the driver's dispatch below.

(defvar nlre--category-bmp-memo)
(defvar nlre--category-suffix-memo)

(defun regexp-fast-path-negative-run (fault fixture)
  (let* ((function
          (pcase fault
            ('function 'assoc-default)
            ('regexp 'nlre--category-suffix-plan)
            ((or 'category-epoch 'category-buffer) 'nlre--category-bmp-sets)
            ('case-fold 're-search-forward)
            (_ (error "Unknown regexp parity fault %S" fault))))
         (original (symbol-function function))
         (string-match-before (symbol-function 'string-match))
         (nlre--category-bmp-memo nil)
         (nlre--category-suffix-memo nil))
    (unwind-protect
        (progn
          (fset function
                (pcase fault
                  ('function
                   (lambda (key alist &optional test default)
                     (funcall original key alist
                              (if (eq test 'string-match) string-match-before test)
                              default)))
                  ('regexp
                   (lambda (pattern)
                     (if nlre--category-suffix-memo
                         (cdr nlre--category-suffix-memo)
                       (funcall original pattern))))
                  ('category-epoch
                   (lambda (table)
                     (let ((memo nlre--category-bmp-memo))
                       (if (and memo (eq table (aref memo 0)))
                           (aref memo 2)
                         (funcall original table)))))
                  ('category-buffer
                   (lambda (table)
                     (if nlre--category-bmp-memo
                         (aref nlre--category-bmp-memo 2)
                       (funcall original table))))
                  ('case-fold
                   (lambda (&rest arguments)
                     (let ((case-fold-search t))
                       (apply original arguments))))))
          (load fixture nil t t))
      (fset function original))))
