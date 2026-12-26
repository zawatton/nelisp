;;; nelisp-wasm-lisp-prelude.el --- Lisp library of the wasm subset -*- lexical-binding: t; -*-

;;; Commentary:

;; Doc 192 §8.  Functions of the wasm Lisp subset that are written in
;; the subset itself.  `nelisp-wasm-lisp' reads this file and compiles
;; into a module the definitions the program needs.  It is never loaded
;; into a host Emacs.
;;
;; A definition named nlw--NAME is the definition of the GNU function
;; NAME.  nlw---NAME is private; the nlw---NAME it calls without
;; defining is a primitive of the front end.

;;; Code:

;;; Numbers

(defun nlw--float (x)
  (if (floatp x) x
    (if (integerp x) (+ x 0.0)
      (signal 'wrong-type-argument (list 'numberp x)))))

(defun nlw--isnan (x)
  (if (floatp x) (not (= x x))
    (signal 'wrong-type-argument (list 'floatp x))))

(defun nlw--zerop (x) (= x 0))

(defun nlw--abs (x)
  (unless (numberp x) (signal 'wrong-type-argument (list 'numberp x)))
  (if (floatp x)
      (nlw---float-abs x)
    (if (< x 0) (- 0 x) x)))

(defun nlw--sqrt (x)
  (nlw---float-sqrt (nlw--float x)))

;; MODE: 0 truncate, 1 floor, 2 ceiling, 3 round to even.
(defun nlw---round-integers (a b mode)
  (let* ((q (/ a b))
         (r (- a (* q b))))
    (if (= r 0) q
      (let ((same (eq (< r 0) (< b 0))))
        (cond
         ((= mode 1) (if same q (- q 1)))
         ((= mode 2) (if same (+ q 1) q))
         ((= mode 3)
          (let* ((twice (nlw--abs (+ r r)))
                 (size (nlw--abs b)))
            (if (or (> twice size)
                    (and (= twice size) (not (= (% q 2) 0))))
                (if same (+ q 1) (- q 1))
              q)))
         (t q))))))

(defun nlw---rounding (n d mode)
  (unless (numberp n) (signal 'wrong-type-argument (list 'numberp n)))
  (cond
   ((null d) (if (floatp n) (nlw---float-quotient n 1 mode) n))
   ((not (numberp d)) (signal 'wrong-type-argument (list 'numberp d)))
   ((= d 0) (signal 'arith-error nil))
   ((or (floatp n) (floatp d)) (nlw---float-quotient n d mode))
   ((= mode 0) (/ n d))
   (t (nlw---round-integers n d mode))))

(defun nlw--truncate (n &optional d) (nlw---rounding n d 0))
(defun nlw--floor (n &optional d) (nlw---rounding n d 1))
(defun nlw--ceiling (n &optional d) (nlw---rounding n d 2))
(defun nlw--round (n &optional d) (nlw---rounding n d 3))

(defun nlw--expt (base power)
  (unless (numberp base) (signal 'wrong-type-argument (list 'numberp base)))
  (unless (numberp power) (signal 'wrong-type-argument (list 'numberp power)))
  ;; A float result needs the C library's `pow'.
  (if (or (floatp base) (floatp power) (< power 0))
      (nlw---decline 15)
    (let ((result 1))
      (while (> power 0)
        (if (= (% power 2) 1) (setq result (* result base)))
        (setq power (/ power 2))
        (if (> power 0) (setq base (* base base))))
      result)))

;;; Reading numbers

(defun nlw---digit (string i base)
  "Value of the character of STRING at I as a digit in BASE, or nil."
  (if (< i (length string))
      (let* ((c (aref string i))
             (d (cond ((and (>= c ?0) (<= c ?9)) (- c ?0))
                      ((and (>= c ?a) (<= c ?z)) (+ 10 (- c ?a)))
                      ((and (>= c ?A) (<= c ?Z)) (+ 10 (- c ?A)))
                      (t 99))))
        (if (< d base) d nil))
    nil))

(defun nlw---at (string i)
  (if (< i (length string)) (aref string i) 0))

(defun nlw---skip-digits (string i)
  (while (nlw---digit string i 10) (setq i (1+ i)))
  i)

(defun nlw---float-end (string i lead)
  "End of the float whose integer part, present if LEAD, ends at I; or nil."
  (let ((trail nil) (exponent nil))
    (if (= (nlw---at string i) ?.) (setq i (1+ i)))
    (when (nlw---digit string i 10)
      (setq trail t)
      (setq i (nlw---skip-digits string i)))
    (when (or (= (nlw---at string i) ?e) (= (nlw---at string i) ?E))
      (let* ((sign (nlw---at string (+ i 1)))
             (j (if (or (= sign ?+) (= sign ?-)) (+ i 2) (+ i 1))))
        (cond
         ((nlw---digit string j 10)
          (setq exponent t)
          (setq i (nlw---skip-digits string j)))
         ((and (= sign ?+)
               (or (and (= (nlw---at string j) ?I) (= (nlw---at string (+ j 1)) ?N)
                        (= (nlw---at string (+ j 2)) ?F))
                   (and (= (nlw---at string j) ?N) (= (nlw---at string (+ j 1)) ?a)
                        (= (nlw---at string (+ j 2)) ?N))))
          (setq exponent t)
          (setq i (+ j 3))))))
    (if (or trail (and lead exponent)) i nil)))

(defun nlw--string-to-number (string &optional base)
  (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
  (cond
   ((null base) (setq base 10))
   ((not (integerp base)) (signal 'wrong-type-argument (list 'fixnump base)))
   ((or (< base 2) (> base 16)) (signal 'args-out-of-range (list base))))
  (let ((i 0) (negative nil) (start 0) (n 0) (lead nil) (digit nil) (end nil))
    (while (or (= (nlw---at string i) 32) (= (nlw---at string i) 9))
      (setq i (1+ i)))
    (setq start i)
    (when (or (= (nlw---at string i) ?-) (= (nlw---at string i) ?+))
      (setq negative (= (nlw---at string i) ?-))
      (setq i (1+ i)))
    (while (setq digit (nlw---digit string i base))
      (setq lead t)
      (setq n (if negative (- (* n base) digit) (+ (* n base) digit)))
      (setq i (1+ i)))
    (if (= base 10) (setq end (nlw---float-end string i lead)))
    (cond (end (nlw---parse-float string start end))
          (lead n)
          (t 0))))

;;; format

(defun nlw---mismatch ()
  (signal 'error (list "Format specifier doesn’t match argument type")))

(defun nlw---spec (conversion arg)
  "The text of ARG under CONVERSION."
  (cond
   ((= conversion ?S) (prin1-to-string arg))
   ((= conversion ?s)
    (cond ((stringp arg) arg)
          ((symbolp arg) (symbol-name arg))
          (t (prin1-to-string arg t))))
   ((= conversion ?c)
    (unless (integerp arg) (nlw---mismatch))
    (make-string 1 arg))
   (t
    (unless (numberp arg) (nlw---mismatch))
    (if (= conversion ?d)
        (if (integerp arg)
            (number-to-string arg)
          (nlw---format-float (+ (nlw---float-trunc arg) 0.0) ?f 0 0))
      (nlw---format-float arg conversion -1 0)))))

(defun nlw---format (format args quoting)
  (unless (stringp format) (signal 'wrong-type-argument (list 'stringp format)))
  (let ((length (length format)) (i 0) (start 0) (pieces nil) (c 0))
    (while (< i length)
      (setq c (aref format i))
      (cond
       ((= c ?%)
        (if (> i start) (setq pieces (cons (substring format start i) pieces)))
        (setq i (1+ i))
        (setq c (nlw---at format i))
        (cond
         ((= c ?%) (setq pieces (cons "%" pieces)))
         (t
          (unless (memq c '(?s ?S ?d ?c ?e ?f ?g))
            (nlw---decline 13))
          (unless args
            (signal 'error (list "Not enough arguments for format string")))
          (setq pieces (cons (nlw---spec c (car args)) pieces))
          (setq args (cdr args))))
        (setq i (1+ i))
        (setq start i))
       ((and quoting (or (= c ?`) (= c ?')))
        (if (> i start) (setq pieces (cons (substring format start i) pieces)))
        (setq pieces (cons (if (= c ?`) "‘" "’") pieces))
        (setq i (1+ i))
        (setq start i))
       (t (setq i (1+ i)))))
    (if (> i start) (setq pieces (cons (substring format start i) pieces)))
    (nlw---concat-list (nreverse pieces))))

(defun nlw--format (format &rest args)
  (nlw---format format args nil))

(defun nlw--format-message (format &rest args)
  (nlw---format format args t))

;;; nelisp-wasm-lisp-prelude.el ends here
