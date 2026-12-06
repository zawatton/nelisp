;;; par-gc-threshold-large.el --- GC follows the Lisp threshold -*- lexical-binding: t; -*-

(defun par-gc-threshold-large-allocate (count bytes)
  (let ((strings (make-vector count nil)))
    (dotimes (i count strings)
      (aset strings i (make-string bytes ?x)))))

(let ((gc-cons-threshold most-positive-fixnum)
      (gc-cons-percentage 0.0))
  (let* ((before gcs-done)
         ;; Retain 1,152 MiB of distinct string storage through the loop.
         (sample (par-gc-threshold-large-allocate 72 (* 16 1024 1024))))
    (prin1 (list 'large-threshold
                 (> (* (length sample) (length (aref sample 71))) (ash 1 30))
                 (= gcs-done before)))
    (terpri)))

;; Release the large population before the low-threshold control.
(garbage-collect)
(let ((gc-cons-threshold 800000)
      (gc-cons-percentage 0.0))
  (let ((before gcs-done))
    (par-gc-threshold-large-allocate 4 (* 1024 1024))
    (prin1 (list 'ordinary-threshold (> gcs-done before)))
    (terpri)))
