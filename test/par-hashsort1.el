;;; par-hashsort1.el --- Hash-table leaves and their fallback cases -*- lexical-binding: t; -*-

(require 'seq)

(defun par-hashsort1-print (&rest values)
  (prin1 values)
  (terpri))

(let ((put (byte-compile '(lambda (key value table) (puthash key value table))))
      (get (byte-compile '(lambda (key table) (gethash key table 'missing))))
      (rem (byte-compile '(lambda (key table) (remhash key table))))
      (short (copy-sequence "café"))
      (long (concat (make-string 250 ?x) "終"))
      (symbol (make-symbol "hashsort1"))
      (pair (list 1 2)))
  (dolist (test '(eq eql equal))
    (let ((table (make-hash-table :test test :size 2)) keys order)
      (setq keys (list nil -1 most-positive-fixnum symbol short long pair))
      (let ((i 0))
        (dolist (key keys)
          (funcall put key (setq i (1+ i)) table)))
      (funcall put (copy-sequence short) 'replacement table)
      (funcall put (copy-sequence long) nil table)
      (funcall put (copy-sequence pair) 'list table)
      (funcall put (make-symbol "hashsort1") 'namesake table)
      (dotimes (i 128)
        (funcall put (+ 100 i) i table))
      (maphash (lambda (_ value) (push value order)) table)
      (par-hashsort1-print
       test (hash-table-count table)
       (mapcar (lambda (key) (funcall get key table)) keys)
       (funcall get 'absent table)
       (equal (nthcdr (- (length order) 128) (nreverse order))
              (number-sequence 0 127)))
      (funcall rem (copy-sequence short) table)
      (funcall rem nil table)
      (funcall rem 'absent table)
      (funcall put 'reused 'slot table)
      (setq order nil)
      (maphash (lambda (_ value) (push value order)) table)
      (par-hashsort1-print
       'reused test (hash-table-count table)
       (funcall get short table) (funcall get nil table)
       (seq-take (nreverse order) 8))))

  (let ((table (make-hash-table :test 'eq :weakness 'key)))
    (funcall put symbol t table)
    (funcall put (make-symbol "discard") t table)
    (garbage-collect)
    (par-hashsort1-print 'weak (hash-table-count table) (funcall get symbol table)))

  (let ((calls 0))
    (define-hash-table-test 'par-hashsort1-custom
      (lambda (a b) (= (mod a 10) (mod b 10)))
      (lambda (x) (setq calls (1+ calls)) (mod x 10)))
    (let ((table (make-hash-table :test 'par-hashsort1-custom :size 1)))
      (funcall put 1 'one table)
      (funcall put 11 'eleven table)
      (par-hashsort1-print 'custom (hash-table-count table) (funcall get 21 table))
      (funcall rem 31 table)
      (par-hashsort1-print 'custom (hash-table-count table) (> calls 0))))
  (define-hash-table-test 'par-hashsort1-error #'eq
    (lambda (key) (if (eq key 'bad) (error "hash callback failed") 0)))
  (let ((table (make-hash-table :test 'par-hashsort1-error)))
    (funcall put 'good t table)
    (condition-case err (funcall put 'bad nil table)
      (error (par-hashsort1-print 'custom-error err (hash-table-count table)
                                 (funcall get 'good table)))))

  (let ((table (make-hash-table)) (original (symbol-function 'puthash))
        (calls 0))
    (unwind-protect
        (progn
          (fset 'puthash (lambda (key value target)
                           (if (eq target table)
                               (progn (setq calls (1+ calls))
                                      (funcall original key (+ value 10) target))
                             (funcall original key value target))))
          (par-hashsort1-print 'redefined (funcall put 1 2 table)
                               calls (funcall get 1 table)))
      (fset 'puthash original))
    (let ((wrapper (lambda (next &rest args)
                     (when (eq (nth 2 args) table) (setq calls (1+ calls)))
                     (apply next args))))
      (unwind-protect
          (progn
            (advice-add 'puthash :around wrapper)
            (par-hashsort1-print 'advised (funcall put 3 4 table)
                                 calls (funcall get 3 table)))
        (advice-remove 'puthash wrapper))))

  (let* ((table (make-hash-table))
         (original (symbol-function 'remhash))
         (seen 0)
         (wrapper (lambda (next key target)
                    (when (eq target table) (setq seen (1+ seen)))
                    (funcall next key target))))
    (funcall put 7 'present table)
    (unwind-protect
        (progn
          (fset 'remhash (lambda (key target)
                           (if (eq target table) 'replacement
                             (funcall original key target))))
          (par-hashsort1-print 'redefined-remhash (funcall rem 7 table)
                               (funcall get 7 table)))
      (fset 'remhash original))
    (unwind-protect
        (progn
          (advice-add 'remhash :around wrapper)
          (par-hashsort1-print 'advised-remhash (funcall rem 7 table) seen
                               (funcall get 7 table)))
      (advice-remove 'remhash wrapper)))

  (condition-case err (funcall put 1 2 'bad-table)
    (error (par-hashsort1-print 'bad-table err))))
