;;; par-native-loop-gc.el --- Native loops survive collections of their unit tables -*- lexical-binding: t; -*-

;; A loaded native unit keeps raw addresses of its guard, import and call
;; tables.  They must outlive every collection: the loops below run after
;; explicit collections, after allocation churn that reuses any freed block,
;; under a small threshold, and across a redefinition of the callee.

(setq native-comp-jit-compilation nil)
(if (fboundp 'nelisp--native-subr-create)
    (progn (require 'nelisp-comp)
           (unless (nelisp-comp--initialize-backend)
             (error "NeLisp native compiler unavailable")))
  (require 'comp))

(defvar pngl-special 17)
(defvar pngl-sink nil)
(defun pngl-get () pngl-special)
(defun pngl-f0 () 1)
(defun pngl-f3 (a b c) (+ a b c))
(defun pngl-callee () 1)

(defun pngl-loop-empty0 (n)
  (let ((i 0) (sum 0))
    (while (< i n) (setq sum (+ sum (pngl-f0)) i (1+ i)))
    sum))
(defun pngl-loop-empty3 (n)
  (let ((i 0) (sum 0))
    (while (< i n) (setq sum (+ sum (pngl-f3 1 2 3)) i (1+ i)))
    sum))
(defun pngl-loop-special (n)
  (let ((i 0) (sum 0))
    (while (< i n) (setq sum (+ sum (let ((pngl-special 23)) (pngl-get))) i (1+ i)))
    sum))
(defun pngl-loop-callee (n)
  (let ((i 0) (sum 0))
    (while (< i n) (setq sum (+ sum (pngl-callee)) i (1+ i)))
    sum))
(defun pngl-loop-alloc (n)
  (let ((i 0) (sum 0))
    (while (< i n)
      (setq pngl-sink (make-vector 16 i)
            sum (+ sum (pngl-f0))
            i (1+ i)))
    sum))

(dolist (name '(pngl-get pngl-f0 pngl-f3 pngl-callee pngl-loop-empty0
                pngl-loop-empty3 pngl-loop-special pngl-loop-callee
                pngl-loop-alloc))
  (native-compile name))

(defun pngl-churn ()
  "Allocate blocks of many sizes so that any freed block is reused."
  (let ((keep nil))
    (dotimes (i 3000)
      (push (make-vector (1+ (% i 48)) (+ 1000003 i)) keep)
      (push (make-string (1+ (% i 400)) ?x) keep)
      (push (cons i (number-to-string i)) keep))
    (length keep)))

(defun pngl-run-all (n)
  (list (pngl-loop-empty0 n) (pngl-loop-empty3 n) (pngl-loop-special n)
        (pngl-loop-callee n) (pngl-loop-alloc n)))

(defun pngl-row (tag value)
  (prin1 (list tag value))
  (terpri))

(pngl-row 'cold (pngl-run-all 1000))

;; Long loops with a collection before each repetition.
(dolist (spec '((pngl-loop-empty0 . 1000000) (pngl-loop-empty3 . 1000000)
                (pngl-loop-special . 50000)))
  (dotimes (_ 3)
    (garbage-collect)
    (setq pngl-sink (funcall (car spec) (cdr spec))))
  (pngl-row (car spec) pngl-sink))

(garbage-collect)
(pngl-churn)
(pngl-row 'after-one-collection (pngl-run-all 100000))

(garbage-collect)
(garbage-collect)
(pngl-churn)
(garbage-collect)
(pngl-churn)
(pngl-row 'after-three-collections (pngl-run-all 100000))

(let ((gc-cons-threshold 100000))
  (pngl-row 'small-threshold (pngl-run-all 100000))
  (garbage-collect)
  (pngl-churn)
  (pngl-row 'small-threshold-after-collection (pngl-run-all 100000)))

(let ((gc-cons-threshold most-positive-fixnum))
  (garbage-collect)
  (pngl-churn)
  (pngl-row 'huge-threshold (pngl-run-all 300000)))

(let ((original (symbol-function 'pngl-callee)))
  (pngl-row 'redefine-before (pngl-loop-callee 50000))
  (fset 'pngl-callee (lambda () 2))
  (garbage-collect)
  (pngl-churn)
  (pngl-row 'redefine-during (pngl-loop-callee 50000))
  (fset 'pngl-callee original)
  (garbage-collect)
  (pngl-churn)
  (pngl-row 'redefine-restored (pngl-loop-callee 50000)))

(garbage-collect)
(pngl-churn)
(pngl-row 'final (pngl-run-all 100000))
