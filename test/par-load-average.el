;;; par-load-average.el --- GNU load-average parity -*- lexical-binding: t; -*-

(dolist (use-floats '(nil t))
  (let ((values (load-average use-floats)))
    (prin1 (list (length values)
                 (mapcar (if use-floats #'floatp #'integerp) values)
                 (mapcar (lambda (value) (>= value 0)) values)))
    (terpri)))

;; Linux supplies live samples to GNU. Use the same conversion as GNU's
;; Fload_average for deterministic samples, and inject raw data in NeLisp.
(let ((samples '(1.13 2.50 0.0)))
  (if (fboundp 'rdf)
      (let ((read-file (symbol-function 'rdf)))
        (unwind-protect
            (progn
              (fset 'rdf (lambda (path)
                           (when (equal path "/proc/loadavg")
                             "1.13 2.50 0.00 1/1 42\n")))
              (unless (and (equal (load-average t) samples)
                           (equal (load-average) '(112 250 0)))
                (error "Unexpected load averages for fixed input"))
              (fset 'rdf (lambda (_path) nil))
              (unless (equal (condition-case err
                                 (load-average)
                               (error err))
                             '(error "load-average not implemented for this operating system"))
                (error "Missing load averages should signal an error")))
          (fset 'rdf read-file)))
    (unless (equal (mapcar (lambda (value) (truncate (* value 100.0))) samples)
                   '(112 250 0))
      (error "Unexpected GNU scaling"))))
