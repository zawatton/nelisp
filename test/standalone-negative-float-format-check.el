;; Negative floats through every native %-conversion.  On Win64 the sign was
;; removed with a float subtraction whose result did not reach the callee, so
;; (format "%.2f" -17.5) printed "-0.00".  The .expected file is GNU Emacs 31.1.
(dolist (value (list -17.5 -0.1 -0.5 -1.0 -2.5 -123456.789 -1e-7 -1e22 -1.7976931348623157e308
                     -5e-324 -0.0 (- (/ 0.0 0.0)) (/ -1.0 0.0) 17.5 0.1))
  (dolist (spec '("%f" "%.0f" "%.2f" "%e" "%.3e" "%g" "%.15g" "%8.1f|" "%-9.1f|" "%08.2f" "%+.1f"))
    (princ (format spec value))
    (princ " "))
  (terpri))
