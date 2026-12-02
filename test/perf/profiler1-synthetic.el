;;; profiler1-synthetic.el --- named calls with a known work ratio -*- lexical-binding: t; -*-

(defun profiler1-slow ()
  (let ((i 0))
    (while (< i 80000)
      (setq i (1+ i)))
    i))

(defun profiler1-fast ()
  (let ((i 0))
    (while (< i 20000)
      (setq i (1+ i)))
    i))

(defun profiler1-parent ()
  (+ (profiler1-fast) (profiler1-slow)))

(let ((start (float-time))
      (count 5))
  (dotimes (_ count)
    (unless (= (profiler1-parent) 100000)
      (error "Unexpected synthetic result")))
  (princ (format "profiler1-synthetic: %s seconds\n" (- (float-time) start))))
