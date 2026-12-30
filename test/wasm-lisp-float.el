;;; -*- lexical-binding: t; -*-
;; Floats and number formatting: compared between GNU, NeLisp and the wasm
;; module.

(defmacro nlw-test (form)
  `(progn (prin1 (condition-case e ,form (error e))) (terpri)))

(defun sum (list) (let ((s 0)) (dolist (x list s) (setq s (+ s x)))))

;; Printed forms.
(nlw-test 1.5)
(nlw-test (list 0.0 -0.0 1.0 -1.0 100.0 1e20 1e21 1e-7 0.1 0.3 123456.789))
(nlw-test (list 1.0e+INF -1.0e+INF 0.0e+NaN -0.0e+NaN))
(nlw-test (list 1e308 5e-324 2.2250738585072014e-308 1.7976931348623157e308))
(nlw-test (list (/ 1.0 3) (/ 2 3.0) (+ 0.1 0.2) 3.141592653589793 1e15 1e16))
(nlw-test (number-to-string -2.5))
(nlw-test (prin1-to-string 2.0))
(nlw-test (concat "x=" (number-to-string 0.25)))

;; Arithmetic and contagion.
(nlw-test (list (+ 1 2.5) (- 1.0) (- 5 0.5) (* 4 0.25) (/ 7 2) (/ 7 2.0) (/ 7 2 2.0)))
(nlw-test (list (1+ 1.5) (1- 1.5) (sum '(1 2 3.5 4)) (- 0.0) (- -0.0)))
(nlw-test (list (/ 1.0 0) (/ 1 0.0) (/ -1 0.0) (/ 0.0 0.0) (/ 1 -0.0)))
(nlw-test (/ 1 0))
(nlw-test (+ 1.5 "a"))
(nlw-test (+ "a" 1.5))
(nlw-test (* 1.0 nil))
(nlw-test (list (mod 7.5 2) (mod -7.5 2) (mod 7.5 -2) (mod 1.5 0) (mod -1.5 1.0e+INF)))
(nlw-test (% 1.5 1))
(nlw-test (mod "a" 1))
(nlw-test (logand 1.5 1))
(nlw-test (list (max 1 2.5) (min 1 2.5) (max 3 2.5) (max 1 0.0e+NaN) (min 0.0e+NaN 1)))
(nlw-test (max 1.0 "a"))

;; Comparisons and equality.
(nlw-test (list (= 1 1.0) (< 1 1.5) (> 1 1.5) (<= 2.0 2) (>= 1.5 2) (/= 1.0 1)))
(nlw-test (list (= 0.0 -0.0) (= 0.0e+NaN 0.0e+NaN) (< 0.0e+NaN 1) (<= 1 0.0e+NaN)))
(nlw-test (list (= 2305843009213693951 2305843009213693951.0)
                (< 2305843009213693951 2305843009213693951.0)
                (= 9007199254740993 9007199254740992.0)
                (> 9007199254740993 9007199254740992.0)))
(nlw-test (= 1 "a"))
(nlw-test (< "a" 1.0))
(nlw-test (list (eql 1.0 1.0) (eql 1.0 1) (eql 0.0 -0.0) (equal 1.5 1.5) (equal 1 1.0)
                (eql 0.0e+NaN 0.0e+NaN) (equal '(1.5 [2.5]) (list 1.5 (vector 2.5)))))
(nlw-test (list (memql 1.0 '(1 1.0 2)) (member 2.0 '(1 2.0)) (memql 3 '(1 3))))
(nlw-test (list (numberp 1.0) (floatp 1.0) (floatp 1) (integerp 1.0) (numberp "1")))
(nlw-test (mapcar #'floatp '(1 1.0)))

;; Conversions and rounding.
(nlw-test (list (float 3) (float 3.5) (truncate 2.7) (truncate -2.7)))
(nlw-test (float "a"))
(nlw-test (list (floor 2.7) (floor -2.7) (ceiling 2.2) (ceiling -2.2)))
(nlw-test (list (round 2.5) (round 3.5) (round -2.5) (round 2.51) (round 7)))
(nlw-test (list (floor 7 2) (floor -7 2) (floor 7 -2) (ceiling 7 2) (ceiling -7 2)
                (round 5 2) (round 7 2) (round -5 2) (truncate -7 2)))
(nlw-test (list (floor 7.5 2) (ceiling 7 2.0) (round 7.5 3) (truncate -7.5 2) (floor 1 0.1)))
(nlw-test (list (floor 7 1.0e+INF) (floor -7 1.0e+INF)))
(nlw-test (truncate 1.0e+INF))
(nlw-test (truncate 0.0e+NaN))
(nlw-test (floor 1.0 0.0))
(nlw-test (floor 1 0))
(nlw-test (floor 1 0.0e+NaN))
(nlw-test (floor "a"))
(nlw-test (floor 1 "a"))
(nlw-test (list (abs -1.5) (abs -0.0) (abs -3) (abs 3.0)))
(nlw-test (list (sqrt 16) (sqrt 2.0) (sqrt -1) (sqrt 0)))
(nlw-test (sqrt "a"))
(nlw-test (list (isnan 0.0e+NaN) (isnan 1.0) (zerop 0.0) (zerop -0.0) (zerop 1)))
(nlw-test (isnan 1))
(nlw-test (list (expt 3 4) (expt -2 3) (expt 7 0)))
(nlw-test (funcall #'floor 2.5))
(nlw-test (apply #'max '(1 2.5 2)))
(nlw-test (mapcar #'truncate '(1.2 3.9 -0.5)))

;; format without widths.
(nlw-test (format "%d|%s|%S" 2.7 2.5 "a"))
(nlw-test (format "%d %d %d" -0.5 1.0e+INF 1e18))
(nlw-test (format "%f|%e|%g" 3.14159 3.14159 3.14159))
(nlw-test (format "%f|%e|%g" 0 -12 100000000))
(nlw-test (format "%g %g %g %g %g" 1e-5 1e-4 123456.0 1234567.0 0.0))
(nlw-test (format "%f %g %e %f" 1.0e+INF -1.0e+INF 0.0e+NaN -0.0))
(nlw-test (format "%e %f" 9.999999999 0.0000005))
(nlw-test (format "%f" 1e22))
(nlw-test (format "%f" 2305843009213693951))
(nlw-test (format "%f" "a"))
(nlw-test (format "%c" 1.5))
(nlw-test (format "%d" "a"))

;; Reading numbers.
(nlw-test (mapcar #'string-to-number
                  '("1.5" "1e3" "1." ".5" "-.5" "+2.5e-2" "1.5e+INF" "-1.0e+INF"
                    "0.0e+NaN" "  -12abc" "1e" "e1" "." "-" "" "12" "-12.0x")))
(nlw-test (list (string-to-number "ff" 16) (string-to-number "1.5" 16)
                (string-to-number "101" 2) (string-to-number "7" 8)))
(nlw-test (string-to-number "1" 17))
(nlw-test (string-to-number 1))
