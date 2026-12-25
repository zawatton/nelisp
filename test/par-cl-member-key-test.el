;;; par-cl-member-key-test.el --- keyed membership parity -*- lexical-binding: t; -*-

(require 'cl-lib)

(let* ((values (list (cons 'first 8) (cons 'second 4) (cons 'third 8)))
       (tail (cdr values))
       (visited nil)
       (key (lambda (entry) (push (car entry) visited) (cdr entry)))
       (test (lambda (needle element) (> needle element)))
       (result (cl-member 5 values :key key :test test)))
  (dolist (row
           (list
            (list 'tail (eq result tail) (nreverse visited))
            (list 'key-only (eq (cl-member 4 values :key #'cdr) tail))
            (list 'miss (cl-member 9 values :test #'= :key #'cdr))
            (list 'duplicate (eq (cl-member 4 values :key #'cdr :key #'car) tail))
            (list 'test-not
                  (eq (cl-member 8 values :key #'cdr :test #'= :test-not #'=) tail))
            (list 'dotted-tail
                  (condition-case err
                      (cl-member 4 '((first . 8) . invalid) :key #'cdr)
                    (wrong-type-argument (car err))))
            (list 'callback-error
                  (condition-case err
                      (cl-member 5 values :key #'cdr
                                 :test (lambda (_needle _element) (signal 'arith-error nil)))
                    (arith-error (car err))))))
    (prin1 row)
    (terpri)))
