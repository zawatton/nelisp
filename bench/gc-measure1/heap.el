;;; heap.el --- Independent live and dead vector populations -*- lexical-binding: t; -*-

(defconst g0-heap-vector-words 32768)
(defvar g0-heap-keep nil)
(defvar g0-heap-live-mib (string-to-number (or (getenv "G0_LIVE_MIB") "0")))
(defvar g0-heap-dead-mib (string-to-number (or (getenv "G0_DEAD_MIB") "0")))

(defun g0-heap-prepare ()
  ;; Use independently allocated vectors with a word-sized element on both
  ;; runtimes.  Leave all dead vectors unreachable before the measured form.
  (setq gc-cons-threshold most-positive-fixnum)
  (let ((collections gcs-done)
        (vectors-per-mib (/ 1048576 (* 8 g0-heap-vector-words))))
    (setq g0-heap-keep (make-vector (* vectors-per-mib g0-heap-live-mib) nil))
    (dotimes (i (length g0-heap-keep))
      (aset g0-heap-keep i (make-vector g0-heap-vector-words t)))
    (dotimes (_ (* vectors-per-mib g0-heap-dead-mib))
      (make-vector g0-heap-vector-words t))
    (unless (= collections gcs-done)
      (error "GC during heap preparation, target population was not established"))))

(defun g0-heap-collect ()
  (let ((collections gcs-done)
        (elapsed gc-elapsed))
    (garbage-collect)
    (unless (= gcs-done (1+ collections))
      (error "Expected one explicit collection"))
    (when (> (length g0-heap-keep) 0)
      (unless (eq (aref (aref g0-heap-keep 0) (1- g0-heap-vector-words)) t)
        (error "Live heap data was corrupted")))
    (princ (format "G0-HEAP live_mib=%d garbage_mib=%d gc_seconds=%.9f\n"
                   g0-heap-live-mib g0-heap-dead-mib (- gc-elapsed elapsed)))))
