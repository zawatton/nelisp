;;; pressure.el --- Native automatic GC under a maximal Lisp threshold -*- lexical-binding: t; -*-

(defvar g0-pressure-keep (make-vector 48 nil))
(defvar g0-pressure-initial gcs-done)

(defun g0-pressure-run ()
  (setq gc-cons-threshold most-positive-fixnum
        gc-cons-percentage 0.6)
  (when (equal (getenv "G0_RESERVE_PRESSURE") "1")
    ;; Reserve address space without touching the payload or allocating
    ;; any Lisp objects. It is released by the process at exit.
    (let ((address (syscall-direct 9 0 (* 6 1024 1024 1024) 0 34 -1 0)))
      (unless (> address 0)
        (error "Could not reserve virtual address space: %S" address))))
  ;; External string mappings increase virtual size without a Lisp GC call.
  (let ((i 0))
    (while (< i (length g0-pressure-keep))
      (aset g0-pressure-keep i (make-string (* 8 1024 1024) ?x))
      (setq i (1+ i))))
  (princ (format "G0-PRESSURE collections=%d\n" (- gcs-done g0-pressure-initial))))
