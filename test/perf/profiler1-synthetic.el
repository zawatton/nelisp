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
  (profiler1-fast)
  (profiler1-slow))

(let ((report (getenv "PROFILER1_REGION")))
  (when report
    (require 'nelisp-profiler)
    (profiler1-parent)
    (nelisp-profiler-start))
  (unwind-protect
      (let ((start (float-time)))
        (dotimes (_ 50)
          (unless (= (profiler1-parent) 80000)
            (error "Unexpected synthetic result")))
        (princ (format "profiler1-synthetic: %s seconds\n" (- (float-time) start))))
    (when report (nelisp-profiler-stop)))
  (when report (nelisp-profiler-report report)))
