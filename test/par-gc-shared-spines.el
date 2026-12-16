;;; par-gc-shared-spines.el --- Mark shared, cyclic and dotted graphs -*- lexical-binding: t; -*-

;; Only ROOTS retains the allocated spines across the collections.  The
;; long spine crosses typed cons blocks; cars share vectors and strings.
(let* ((gc-cons-threshold most-positive-fixnum)
       (roots (make-vector 8 nil)))
  (let ((tail (list "tail" (vector 'shared 23)))
        (head nil))
    (setq head tail)
    (dotimes (i 9000)
      (setq head (cons (vector i tail) head)))
    (aset roots 0 head)
    (aset roots 1 tail)
    (aset roots 2 (cons head tail))
    (aset roots 3 (cons tail 'dotted))
    (aset roots 4 (cons nil nil))
    (setcar (aref roots 4) (aref roots 4))
    (setcdr (aref roots 4) (aref roots 4))
    (aset roots 5 (vector roots tail head)))
  (dotimes (cycle 3)
    ;; Force dead blocks around the retained objects, then collect again
    ;; after rebuilding the free lists on the preceding cycle.
    (dotimes (i 24)
      (make-list 5000 (make-vector 9 cycle)))
    (garbage-collect)
    (let* ((head (aref roots 0))
           (tail (nthcdr 9000 head))
           (cyclic (aref roots 4)))
      (prin1
       (list 'shared-spines cycle
             (= (length head) 9002)
             (= (aref (car head) 0) 8999)
             (= (aref (car (nthcdr 8999 head)) 0) 0)
             (eq tail (aref roots 1))
             (eq (aref (car head) 1) tail)
             (equal (car tail) "tail")
             (eq (car (aref roots 2)) head)
             (eq (cdr (aref roots 3)) 'dotted)
             (eq (car cyclic) cyclic)
             (eq (cdr cyclic) cyclic)
             (eq (aref (aref roots 5) 0) roots)))
      (terpri))))
