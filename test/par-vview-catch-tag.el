;;; -*- lexical-binding: t; -*-
;; Catch tags compare with `eq': the same object is caught, an equal but
;; distinct bignum, string, cons or uninterned symbol is not.  Run through the
;; interpreter and the bytecode VM (whose catch keeps its tag in a slot).
(require 'bytecomp)
(defun vview-ct-try (tag thrown)
  (condition-case nil (catch tag (throw thrown 'caught) 'fell) (no-catch 'no-catch)))
(defun vview-ct-run ()
  (let* ((f1 (+ 1.0 0.5)) (b1 (expt 2 70)) (b2 (expt 2 70))
         (s1 (copy-sequence "ab")) (s2 (copy-sequence "ab"))
         (u1 (make-symbol "foo")) (u2 (make-symbol "foo")) (i1 (intern "foo"))
         (c1 (list 1)) (v1 (vector 1)))
    (list (vview-ct-try f1 f1) (vview-ct-try b1 b2) (vview-ct-try b1 b1)
          (vview-ct-try u1 i1) (vview-ct-try i1 u1) (vview-ct-try u1 u2)
          (vview-ct-try u1 u1) (vview-ct-try s1 s2) (vview-ct-try s1 s1)
          (vview-ct-try 5 5) (vview-ct-try ?a ?a) (vview-ct-try nil nil)
          (vview-ct-try t t) (vview-ct-try 'foo (intern "foo"))
          (vview-ct-try c1 (list 1)) (vview-ct-try c1 c1)
          (vview-ct-try v1 (vector 1)) (vview-ct-try v1 v1)
          (vview-ct-try 1 1.0))))
(prin1 (vview-ct-run)) (terpri)
(byte-compile 'vview-ct-try)
(byte-compile 'vview-ct-run)
(prin1 (vview-ct-run)) (terpri)
