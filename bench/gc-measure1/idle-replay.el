;;; idle-replay.el --- Batch replay of an idle heap collection -*- lexical-binding: t; -*-

;; 1792 MiB live, then 90 bursts of 25 MiB of temporary payload.
;; The caller loads heap.el first. This fixture models allocation and the
;; explicit collection at idle entry without running a window system.
(defun g0-idle-replay ()
  (setq gc-cons-threshold most-positive-fixnum gc-cons-percentage 0.6
        g0-heap-live-mib 1792 g0-heap-dead-mib 0)
  (g0-heap-prepare)
  (let ((before gcs-done)
        (elapsed gc-elapsed)
        (bursts 90)
        (buffers-per-burst 100))
    (dotimes (_ bursts)
      (dotimes (i buffers-per-burst)
        (if (< i 50)
            (make-vector g0-heap-vector-words t)
          (make-string (* 8 g0-heap-vector-words) ?x))))
    (princ (format "G0-IDLE pre_count=%d pre_gc_seconds=%.9f live_mib=%d allocated_mib=%d\n"
                   (- gcs-done before) (- gc-elapsed elapsed)
                   g0-heap-live-mib (* bursts 25))))
  (sleep-for 1)
  (setq g0-heap-dead-mib 2250)
  (g0-heap-collect)
  (setq g0-heap-dead-mib 0)
  (g0-heap-collect))
