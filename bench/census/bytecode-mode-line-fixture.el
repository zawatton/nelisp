;;; bytecode-mode-line-fixture.el --- Small compiled workload for bcm -*- lexical-binding: t; -*-

(defvar-local bcm-fixture-local-prefix "buf")
(defvar bcm-fixture-dynamic-tag "dyn")

(defun bcm-fixture-fixed (prefix n)
  (concat prefix (format ":%03d" n)))

(defun bcm-fixture-optional (prefix n &optional suffix)
  (concat prefix (format ":%03d" n) (or suffix "")))

(defun bcm-fixture-rest (prefix n &rest suffixes)
  (apply #'concat prefix (format ":%03d" n) suffixes))

(defun bcm-fixture-guard (n)
  (condition-case nil
      (number-to-string (/ 1 n))
    (arith-error "zero")))

;; Fifty distinct named functions are kept explicit so GNU byte-compilation
;; emits the same compiled call targets every time.

(defun bcm-fixture-segment-00 (n buffer)
  "Compiled segment 00."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 0)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    (when (> n 0) (setq marked (concat marked ":hot")))
    (setq marked (concat marked ":" (bcm-fixture-guard
                                  (if (= (% n 7) 0) 0 1))))
    marked))

(defun bcm-fixture-segment-01 (n buffer &optional choice)
  "Compiled segment 01."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 1) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-02 (n buffer &rest tail)
  "Compiled segment 02."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 2) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-03 (n buffer)
  "Compiled segment 03."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 3)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-04 (n buffer &optional choice)
  "Compiled segment 04."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 4) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-05 (n buffer &rest tail)
  "Compiled segment 05."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 5) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-06 (n buffer)
  "Compiled segment 06."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 6)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-07 (n buffer &optional choice)
  "Compiled segment 07."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 7) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-08 (n buffer &rest tail)
  "Compiled segment 08."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 8) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-09 (n buffer)
  "Compiled segment 09."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 9)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-10 (n buffer &optional choice)
  "Compiled segment 10."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 10) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-11 (n buffer &rest tail)
  "Compiled segment 11."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 11) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-12 (n buffer)
  "Compiled segment 12."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 12)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-13 (n buffer &optional choice)
  "Compiled segment 13."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 13) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-14 (n buffer &rest tail)
  "Compiled segment 14."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 14) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-15 (n buffer)
  "Compiled segment 15."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 15)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-16 (n buffer &optional choice)
  "Compiled segment 16."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 16) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-17 (n buffer &rest tail)
  "Compiled segment 17."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 17) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-18 (n buffer)
  "Compiled segment 18."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 18)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-19 (n buffer &optional choice)
  "Compiled segment 19."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 19) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-20 (n buffer &rest tail)
  "Compiled segment 20."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 20) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-21 (n buffer)
  "Compiled segment 21."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 21)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-22 (n buffer &optional choice)
  "Compiled segment 22."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 22) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-23 (n buffer &rest tail)
  "Compiled segment 23."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 23) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-24 (n buffer)
  "Compiled segment 24."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 24)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-25 (n buffer &optional choice)
  "Compiled segment 25."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 25) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-26 (n buffer &rest tail)
  "Compiled segment 26."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 26) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-27 (n buffer)
  "Compiled segment 27."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 27)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-28 (n buffer &optional choice)
  "Compiled segment 28."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 28) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-29 (n buffer &rest tail)
  "Compiled segment 29."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 29) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-30 (n buffer)
  "Compiled segment 30."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 30)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-31 (n buffer &optional choice)
  "Compiled segment 31."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 31) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-32 (n buffer &rest tail)
  "Compiled segment 32."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 32) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-33 (n buffer)
  "Compiled segment 33."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 33)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-34 (n buffer &optional choice)
  "Compiled segment 34."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 34) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-35 (n buffer &rest tail)
  "Compiled segment 35."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 35) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-36 (n buffer)
  "Compiled segment 36."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 36)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-37 (n buffer &optional choice)
  "Compiled segment 37."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 37) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-38 (n buffer &rest tail)
  "Compiled segment 38."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 38) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-39 (n buffer)
  "Compiled segment 39."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 39)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-40 (n buffer &optional choice)
  "Compiled segment 40."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 40) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-41 (n buffer &rest tail)
  "Compiled segment 41."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 41) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-42 (n buffer)
  "Compiled segment 42."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 42)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-43 (n buffer &optional choice)
  "Compiled segment 43."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 43) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-44 (n buffer &rest tail)
  "Compiled segment 44."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 44) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-45 (n buffer)
  "Compiled segment 45."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 45)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-46 (n buffer &optional choice)
  "Compiled segment 46."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 46) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-47 (n buffer &rest tail)
  "Compiled segment 47."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (apply #'bcm-fixture-rest prefix (+ n 47) branch tail))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-48 (n buffer)
  "Compiled segment 48."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (piece (bcm-fixture-fixed prefix (+ n 48)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-segment-49 (n buffer &optional choice)
  "Compiled segment 49."
  (let* ((prefix (buffer-local-value 'bcm-fixture-local-prefix buffer))
         (branch (cond ((zerop (% n 3)) "zero")
                       ((> n 0) "positive")
                       (t "negative")))
         (piece (bcm-fixture-optional prefix (+ n 49) (or choice branch)))
         (text (concat piece ":" bcm-fixture-dynamic-tag))
         (marked (propertize text 'face 'bold)))
    marked))

(defun bcm-fixture-round (segments round buffers &optional verify-properties)
  (let ((total 0))
    (let ((index -1))
      (dolist (segment segments)
        (setq index (1+ index))
        (let* ((buffer (nth (% (+ round index) 2) buffers))
               (result (cond
                        ((= (% index 3) 0) (funcall segment round buffer))
                        ((= (% index 3) 1) (funcall segment round buffer "opt"))
                        (t (funcall segment round buffer "!" ".")))))
          (when (and verify-properties (= index 0)
                     (not (eq (get-text-property 0 'face result) 'bold)))
            (error "bcm segment lost its face property"))
          (setq total (+ total (length result)
                         (aref result 0)
                         (aref result (1- (length result))))))))
    total))

(defun bcm-fixture-segments ()
  (list
   #'bcm-fixture-segment-00
   #'bcm-fixture-segment-01
   #'bcm-fixture-segment-02
   #'bcm-fixture-segment-03
   #'bcm-fixture-segment-04
   #'bcm-fixture-segment-05
   #'bcm-fixture-segment-06
   #'bcm-fixture-segment-07
   #'bcm-fixture-segment-08
   #'bcm-fixture-segment-09
   #'bcm-fixture-segment-10
   #'bcm-fixture-segment-11
   #'bcm-fixture-segment-12
   #'bcm-fixture-segment-13
   #'bcm-fixture-segment-14
   #'bcm-fixture-segment-15
   #'bcm-fixture-segment-16
   #'bcm-fixture-segment-17
   #'bcm-fixture-segment-18
   #'bcm-fixture-segment-19
   #'bcm-fixture-segment-20
   #'bcm-fixture-segment-21
   #'bcm-fixture-segment-22
   #'bcm-fixture-segment-23
   #'bcm-fixture-segment-24
   #'bcm-fixture-segment-25
   #'bcm-fixture-segment-26
   #'bcm-fixture-segment-27
   #'bcm-fixture-segment-28
   #'bcm-fixture-segment-29
   #'bcm-fixture-segment-30
   #'bcm-fixture-segment-31
   #'bcm-fixture-segment-32
   #'bcm-fixture-segment-33
   #'bcm-fixture-segment-34
   #'bcm-fixture-segment-35
   #'bcm-fixture-segment-36
   #'bcm-fixture-segment-37
   #'bcm-fixture-segment-38
   #'bcm-fixture-segment-39
   #'bcm-fixture-segment-40
   #'bcm-fixture-segment-41
   #'bcm-fixture-segment-42
   #'bcm-fixture-segment-43
   #'bcm-fixture-segment-44
   #'bcm-fixture-segment-45
   #'bcm-fixture-segment-46
   #'bcm-fixture-segment-47
   #'bcm-fixture-segment-48
   #'bcm-fixture-segment-49
   ))

(defun bcm-fixture-driver (repetitions buffers)
  "Warm all fifty segments once, then checksum REPETITIONS rounds."
  (let ((total 0) (segments (bcm-fixture-segments))
        (bcm-fixture-dynamic-tag "scope"))
    (bcm-fixture-round segments 0 buffers t)
    (dotimes (round repetitions)
      (setq total (+ total (bcm-fixture-round segments round buffers))))
    total))

(defconst bcm-fixture-expected '((0 . 0) (1 . 11487) (1000 . 11479140))
  "Checked GNU Emacs 31.1 checksums, extended for census sizes.")

(provide 'bytecode-mode-line-fixture)
