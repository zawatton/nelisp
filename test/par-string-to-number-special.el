;;; -*- lexical-binding: t -*-
(dolist (s '("1.0e+NaN" "-0.0e+NaN" "1.0e+INF" "-1.5e+INF" " 2.0e+NaNxx" "12.5" "1e3z"))
  (let ((a (string-to-number s))
        (b (let ((read-symbol-shorthands '(("zz-" . "yy-")))) (string-to-number s)))
        (c (let ((read-circle nil)) (string-to-number s))))
    (princ (format "%S %S %S %S\n" s a b c))))
