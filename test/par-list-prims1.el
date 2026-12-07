;;; par-list-prims1.el --- identity and mutation in list removal -*- lexical-binding: t; -*-

(defun par-list-prims1-report (function test value)
  (prin1 (list function test value))
  (terpri))

(defun par-list-prims1-case (function test needle items &optional args)
  (let* ((second (cdr items))
         (result (apply function needle items args)))
    (par-list-prims1-report
     function test (list items result (eq result items) (eq result second)))))

(defun par-list-prims1-improper (function test needle items)
  (let ((result (condition-case err
                    (funcall function needle items)
                  (error err))))
    (par-list-prims1-report function test (list items result))))

(dolist (function '(delq remq))
  (par-list-prims1-case function 'empty 1 nil)
  (par-list-prims1-case function 'singleton-hit 1 (list 1))
  (par-list-prims1-case function 'singleton-miss 1 (list 2))
  (par-list-prims1-case function 'first 1 (list 1 2 3))
  (par-list-prims1-case function 'middle 2 (list 1 2 3))
  (par-list-prims1-case function 'last 3 (list 1 2 3))
  (par-list-prims1-case function 'duplicate 'a (list 'b 'a 'a 'c 'a))
  (par-list-prims1-case function 'absent 'a (list 'b 'c))
  (let ((same (copy-sequence "key")))
    (par-list-prims1-case function 'string same
                          (list 'keep (copy-sequence same) same)))
  (let* ((key (make-symbol "key"))
         (other (make-symbol "key")))
    (par-list-prims1-case function 'uninterned key (list 'keep other key)))
  (let* ((tail (list 3))
         (items (cons 1 (cons 2 tail)))
         (result (funcall function 2 items)))
    (par-list-prims1-report function 'surviving-tail (eq (cdr result) tail)))
  (par-list-prims1-improper function 'improper-head 1 (cons 1 2))
  (par-list-prims1-improper function 'improper-middle 2 (cons 1 (cons 2 (cons 3 4)))))

(dolist (function '(assq-delete-all assoc-delete-all rassq-delete-all))
  (let ((pair (if (eq function 'rassq-delete-all)
                  (lambda (key) (cons 'value key))
                (lambda (key) (cons key 'value)))))
    (par-list-prims1-case function 'first 1
                          (mapcar pair '(1 2 3)))
    (par-list-prims1-case function 'middle 2
                          (mapcar pair '(1 2 3)))
    (par-list-prims1-case function 'last 3
                          (mapcar pair '(1 2 3)))
    (par-list-prims1-case function 'duplicate 'a
                          (mapcar pair '(b a a c a)))
    (par-list-prims1-case function 'absent 'a
                          (mapcar pair '(b c)))
    (par-list-prims1-case function 'non-cons 'a
                          (list 'keep (funcall pair 'a) nil))
    (let ((same (copy-sequence "key")))
      (par-list-prims1-case function 'string same
                            (list 'keep (funcall pair (copy-sequence same))
                                  (funcall pair same))))
    (par-list-prims1-improper function 'improper-head 1 (cons (funcall pair 1) 2))
    (par-list-prims1-improper function 'improper-middle 2
                             (cons (funcall pair 1)
                                   (cons (funcall pair 2)
                                         (cons (funcall pair 3) 4))))))

(par-list-prims1-case 'assoc-delete-all 'custom-test "KEY"
                      (list (cons "keep" 1) (cons "key" 2))
                      (list #'string-equal-ignore-case))
