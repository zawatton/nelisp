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

;; Primitives the front end provides.
(declare-function nlw---decline "ext:nelisp-wasm-lisp")
(declare-function nlw---float-quotient "ext:nelisp-wasm-lisp")
(declare-function nlw---float-sqrt "ext:nelisp-wasm-lisp")
(declare-function nlw---float-abs "ext:nelisp-wasm-lisp")
(declare-function nlw---float-trunc "ext:nelisp-wasm-lisp")
(declare-function nlw---format-float "ext:nelisp-wasm-lisp")
(declare-function nlw---parse-float "ext:nelisp-wasm-lisp")
(declare-function nlw---concat-list "ext:nelisp-wasm-lisp")
(declare-function nlw---vector-of-list "ext:nelisp-wasm-lisp")
(declare-function nlw---record-of-list "ext:nelisp-wasm-lisp")
(declare-function nlw---new-object "ext:nelisp-wasm-lisp")
(declare-function nlw---slot "ext:nelisp-wasm-lisp")
(declare-function nlw---set-slot "ext:nelisp-wasm-lisp")
(declare-function nlw---sxhash "ext:nelisp-wasm-lisp")
(declare-function nlw---hash-table-object-p "ext:nelisp-wasm-lisp")

;;; Numbers

(defun nlw--float (x)
  (if (floatp x) x
    (if (integerp x) (+ x 0.0)
      (signal 'wrong-type-argument (list 'numberp x)))))

(defun nlw--isnan (x)
  (if (floatp x) (not (= x x))
    (signal 'wrong-type-argument (list 'floatp x))))

(defun nlw--zerop (x) (= x 0))

(defun nlw--lognot (n)
  (unless (integerp n) (signal 'wrong-type-argument (list 'integerp n)))
  (- -1 n))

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

(defun nlw---pad (n c)
  (if (> n 0) (make-string n c) ""))

(defun nlw---magnitude (x base upper)
  "The digits of the integer X without its sign in BASE."
  (let ((digits (if upper "0123456789ABCDEF" "0123456789abcdef"))
        (pieces nil) (r 0))
    (while (progn
             (setq r (% x base))
             (if (< r 0) (setq r (- 0 r)))
             (setq pieces (cons (substring digits r (1+ r)) pieces))
             (setq x (/ x base))
             (/= x 0)))
    (nlw---concat-list pieces)))

;; The width of TEXT in columns; wide characters decline.
(defun nlw---width (text)
  (let ((i 0) (length (length text)))
    (while (< i length)
      (if (>= (aref text i) 768) (nlw---decline 17))
      (setq i (1+ i)))
    length))

(defun nlw---pad-field (text width field minus)
  (if (< width field)
      (if minus
          (concat text (nlw---pad (- field width) 32))
        (concat (nlw---pad (- field width) 32) text))
    text))

;; The string conversions %s, %S and a non-ASCII %c.
(defun nlw---format-string (text field precision minus)
  (cond
   ((eql precision 0) (nlw---pad-field "" 0 field minus))
   (t
    (if (and precision (< precision (length text)))
        (setq text (substring text 0 precision)))
    (if (= field 0) text
      (nlw---pad-field text (nlw---width text) field minus)))))

;; The integer conversions.  Returns (SIGN PREFIX DIGITS).
(defun nlw---format-integer (conversion arg precision plus space sharp)
  (let ((negative nil) (digits "") (prefix "") (base 10) (excess 0))
    (cond
     ((and (floatp arg) (memq conversion '(?d ?i)))
      ;; Truncate, and print -0 as 0.
      (setq digits (nlw---format-float (+ (nlw---float-trunc arg) 0.0) ?f 0 0))
      (when (= (aref digits 0) ?-)
        (setq negative t)
        (setq digits (substring digits 1)))
      (if precision (setq excess (- precision (length digits)))))
     (t
      (cond
       ((floatp arg)
        (setq negative (<= arg -1))
        (setq arg (nlw--truncate (nlw--abs arg))))
       (t (setq negative (< arg 0))))
      (setq base (cond ((memq conversion '(?d ?i)) 10)
                       ((= conversion ?o) 8)
                       ((= conversion ?b) 2)
                       ((= conversion ?B) 2)
                       (t 16)))
      (setq digits (if (and (eql precision 0) (= arg 0)) ""
                     (nlw---magnitude arg base (= conversion ?X))))
      (if precision (setq excess (- precision (length digits))))
      (when (and sharp (/= arg 0))
        (cond ((= conversion ?x) (setq prefix "0x"))
              ((= conversion ?X) (setq prefix "0X"))
              ((= conversion ?b) (setq prefix "0b"))
              ((= conversion ?B) (setq prefix "0B"))))))
    (if (> excess 0) (setq digits (concat (nlw---pad excess ?0) digits)))
    (if (and sharp (= conversion ?o)
             (not (and (> (length digits) 0) (= (aref digits 0) ?0))))
        (setq digits (concat "0" digits)))
    (list (cond (negative "-") (plus "+") (space " ") (t ""))
          prefix digits)))

(defun nlw---hex-digit-p (c)
  (or (and (>= c ?0) (<= c ?9))
      (and (>= c ?a) (<= c ?f))
      (and (>= c ?A) (<= c ?F))))

(defun nlw---format-number (conversion arg field precision minus plus space sharp zero)
  (unless (numberp arg) (nlw---mismatch))
  (let ((sign "") (prefix "") (body "") (length 0))
    (cond
     ((memq conversion '(?e ?f ?g))
      (if (and precision (> precision 700)) (nlw---decline 16))
      (setq body (nlw---format-float
                  arg conversion (or precision -1)
                  (+ (if sharp 1 0) (if plus 2 0) (if space 4 0))))
      (when (memq (nlw---at body 0) '(?- ?+ 32))
        (setq sign (substring body 0 1))
        (setq body (substring body 1))))
     (t
      (if precision (setq zero nil))
      (let ((parts (nlw---format-integer conversion arg precision plus space sharp)))
        (setq sign (car parts))
        (setq prefix (nth 1 parts))
        (setq body (nth 2 parts)))))
    (setq length (+ (length sign) (length prefix) (length body)))
    (cond
     ((>= length field) (concat sign prefix body))
     ((and zero (nlw---hex-digit-p (nlw---at body 0)))
      (concat sign prefix (nlw---pad (- field length) ?0) body))
     (minus (concat sign prefix body (nlw---pad (- field length) 32)))
     (t (concat (nlw---pad (- field length) 32) sign prefix body)))))

(defun nlw---format (format args quoting)
  (unless (stringp format) (signal 'wrong-type-argument (list 'stringp format)))
  (let ((length (length format)) (i 0) (start 0) (pieces nil) (c 0) (n 0))
    (while (< i length)
      (setq c (aref format i))
      (cond
       ((= c ?%)
        (if (> i start) (setq pieces (cons (substring format start i) pieces)))
        (setq i (1+ i))
        (let ((minus nil) (plus nil) (space nil) (sharp nil) (zero nil)
              (field 0) (precision nil) (number nil) (flag t))
          ;; %N$ takes the argument N.
          (when (nlw---digit format i 10)
            (let ((j (nlw---skip-digits format i)))
              (when (= (nlw---at format j) ?$)
                (setq number (nlw--string-to-number (substring format i j)))
                (setq n (- number 1))
                (setq i (1+ j)))))
          (while flag
            (setq c (nlw---at format i))
            (cond ((= c ?-) (setq minus t))
                  ((= c ?+) (setq plus t))
                  ((= c 32) (setq space t))
                  ((= c ?#) (setq sharp t))
                  ((= c ?0) (setq zero t))
                  (t (setq flag nil)))
            (if flag (setq i (1+ i))))
          (if plus (setq space nil))
          (if minus (setq zero nil))
          (while (nlw---digit format i 10)
            (setq field (+ (* field 10) (nlw---digit format i 10)))
            (if (> field 100000) (nlw---decline 16))
            (setq i (1+ i)))
          (when (= (nlw---at format i) ?.)
            (setq i (1+ i))
            (setq precision 0)
            (while (nlw---digit format i 10)
              (setq precision (+ (* precision 10) (nlw---digit format i 10)))
              (if (> precision 100000) (nlw---decline 16))
              (setq i (1+ i))))
          (unless (< i length)
            (signal 'error
                    (list "Format string ends in middle of format specifier")))
          (setq c (aref format i))
          (setq i (1+ i))
          (setq start i)
          (cond
           ((= c ?%) (setq pieces (cons "%" pieces)))
           (t
            (setq n (1+ n))
            (if (> n (length args))
                (signal 'error (list "Not enough arguments for format string")))
            (let ((arg (if (= n 0) format (nth (- n 1) args))))
              (cond
               ((or (= c ?S)
                    (and (= c ?s) (not (stringp arg)) (not (symbolp arg))))
                (setq arg (prin1-to-string arg (= c ?s)))
                (setq c ?s))
               ((and (= c ?c) (integerp arg) (>= arg 128))
                (setq arg (make-string 1 arg))
                (setq c ?s)))
              (if (symbolp arg) (setq arg (symbol-name arg)))
              (setq pieces
                    (cons
                     (cond
                      ((= c ?s)
                       (nlw---format-string arg field precision minus))
                      ((not (memq c '(?c ?d ?e ?f ?g ?i ?o ?x ?X ?b ?B)))
                       (signal 'error
                               (list (concat "Invalid format operation %"
                                             (make-string 1 c)))))
                      ((= c ?c)
                       (unless (integerp arg) (nlw---mismatch))
                       (nlw---pad-field
                        (if (eql precision 0) "" (make-string 1 arg))
                        (if (eql precision 0) 0 1)
                        field minus))
                      (t (nlw---format-number c arg field precision
                                              minus plus space sharp zero)))
                     pieces)))))))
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

;;; Sequences and strings

(defun nlw--identity (x) x)

(defun nlw--ignore (&rest _) nil)

(defun nlw--elt (sequence n)
  (cond ((consp sequence) (car (nthcdr n sequence)))
        ((null sequence) nil)
        ((or (vectorp sequence) (stringp sequence)) (aref sequence n))
        (t (signal 'wrong-type-argument (list 'sequencep sequence)))))

(defun nlw--last (list &optional n)
  (when list
    (let ((length 0) (tail list))
      (while (consp tail)
        (setq length (1+ length))
        (setq tail (cdr tail)))
      (nthcdr (max 0 (- length (or n 1))) list))))

(defun nlw--delq (element list)
  (while (and (consp list) (eq element (car list)))
    (setq list (cdr list)))
  (let ((tail list))
    (while (consp (cdr tail))
      (if (eq element (car (cdr tail)))
          (setcdr tail (cdr (cdr tail)))
        (setq tail (cdr tail)))))
  list)

(defun nlw--delete (element sequence)
  (cond
   ((vectorp sequence)
    (let ((kept nil) (i 0))
      (while (< i (length sequence))
        (unless (equal (aref sequence i) element)
          (setq kept (cons (aref sequence i) kept)))
        (setq i (1+ i)))
      (nlw---vector-of-list (nreverse kept))))
   ((not (listp sequence)) (nlw---decline 18))
   (t
    (while (and (consp sequence) (equal element (car sequence)))
      (setq sequence (cdr sequence)))
    (let ((tail sequence))
      (while (consp (cdr tail))
        (if (equal element (car (cdr tail)))
            (setcdr tail (cdr (cdr tail)))
          (setq tail (cdr tail)))))
    sequence)))

(defun nlw--nconc (&rest lists)
  (let ((result nil) (end nil))
    (while lists
      (let ((list (car lists)))
        (when list
          (if result
              (setcdr end list)
            (setq result list))
          (when (cdr lists)
            (unless (consp list)
              (signal 'wrong-type-argument (list 'consp list)))
            (setq end list)
            (while (consp (cdr end)) (setq end (cdr end))))))
      (setq lists (cdr lists)))
    result))

(defun nlw--mapcan (function sequence)
  (apply (function nlw--nconc) (mapcar function sequence)))

(defun nlw--vconcat (&rest sequences)
  (let ((all nil))
    (while sequences
      (setq all (append all (append (car sequences) nil)))
      (setq sequences (cdr sequences)))
    (nlw---vector-of-list all)))

(defun nlw--number-sequence (from &optional to inc)
  (if (or (not to) (= from to))
      (list from)
    (or inc (setq inc 1))
    (when (zerop inc) (signal 'error (list "The increment can not be zero")))
    (let ((result nil) (next from) (n 0))
      (if (> inc 0)
          (while (<= next to)
            (setq result (cons next result))
            (setq n (1+ n))
            (setq next (+ from (* n inc))))
        (while (>= next to)
          (setq result (cons next result))
          (setq n (1+ n))
          (setq next (+ from (* n inc)))))
      (nreverse result))))

(defun nlw--cl-remove-if (predicate list)
  (let ((kept nil))
    (while list
      (unless (funcall predicate (car list))
        (setq kept (cons (car list) kept)))
      (setq list (cdr list)))
    (nreverse kept)))

(defun nlw--cl-remove-if-not (predicate list)
  (nlw--cl-remove-if (lambda (x) (not (funcall predicate x))) list))

(defun nlw--cl-reduce (function sequence &rest keys)
  (let* ((list (append sequence nil))
         (initial (memq :initial-value keys))
         (result (cond (initial (car (cdr initial)))
                       (list (prog1 (car list) (setq list (cdr list))))
                       (t (funcall function)))))
    (while list
      (setq result (funcall function result (car list)))
      (setq list (cdr list)))
    result))

;; Sorting, as GNU 31: a stable merge sort.  `value<' is the default order.

(defun nlw---mismatch-types (a b)
  (signal 'type-mismatch (list a b)))

(defun nlw--value< (a b)
  (cond
   ((numberp a)
    (if (numberp b) (< a b) (nlw---mismatch-types a b)))
   ((stringp a)
    (if (stringp b) (string< a b) (nlw---mismatch-types a b)))
   ((or (consp a) (and (null a) (consp b)))
    (if (listp b) (nlw---list< a b) (nlw---mismatch-types a b)))
   ((symbolp a)
    (cond ((symbolp b) (string< a b))
          (t (nlw---mismatch-types a b))))
   ((or (vectorp a) (recordp a))
    (if (if (vectorp a) (vectorp b) (recordp b))
        (let ((i 0) (n (min (length a) (length b))))
          (while (and (< i n) (not (nlw--value< (aref a i) (aref b i)))
                      (not (nlw--value< (aref b i) (aref a i))))
            (setq i (1+ i)))
          (if (< i n)
              (nlw--value< (aref a i) (aref b i))
            (< (length a) (length b))))
      (nlw---mismatch-types a b)))
   (t (nlw---decline 18))))

(defun nlw---list< (a b)
  (while (and (consp a) (consp b)
              (not (nlw--value< (car a) (car b)))
              (not (nlw--value< (car b) (car a))))
    (setq a (cdr a))
    (setq b (cdr b)))
  (cond ((and (consp a) (consp b)) (nlw--value< (car a) (car b)))
        ((null a) (not (null b)))
        ((null b) nil)
        (t (nlw--value< a b))))

;; Merge the runs of V from LOW below MIDDLE and from MIDDLE below HIGH,
;; using BUFFER.  An element of the second run goes first only when the
;; predicate puts it before the first run's.
(defun nlw---merge (v buffer low middle high key lessp)
  (let ((i 0) (n (- middle low)) (j middle) (k low))
    (while (< i n)
      (aset buffer i (aref v (+ low i)))
      (setq i (1+ i)))
    (setq i 0)
    (while (and (< i n) (< j high))
      (if (if key
              (funcall lessp (funcall key (aref v j)) (funcall key (aref buffer i)))
            (funcall lessp (aref v j) (aref buffer i)))
          (progn (aset v k (aref v j)) (setq j (1+ j)))
        (aset v k (aref buffer i))
        (setq i (1+ i)))
      (setq k (1+ k)))
    (while (< i n)
      (aset v k (aref buffer i))
      (setq i (1+ i))
      (setq k (1+ k)))))

(defun nlw---sort-vector (v key lessp reverse)
  (let ((n (length v)) (width 1) (buffer nil))
    (if reverse (nlw---reverse-vector v))
    (when (> n 1)
      (setq buffer (make-vector n nil))
      (while (< width n)
        (let ((low 0))
          (while (< (+ low width) n)
            (nlw---merge v buffer low (+ low width)
                         (min n (+ low width width)) key lessp)
            (setq low (+ low width width))))
        (setq width (+ width width))))
    (if reverse (nlw---reverse-vector v))
    v))

(defun nlw---reverse-vector (v)
  (let ((i 0) (j (1- (length v))) (x nil))
    (while (< i j)
      (setq x (aref v i))
      (aset v i (aref v j))
      (aset v j x)
      (setq i (1+ i))
      (setq j (1- j)))))

(defun nlw--sort (sequence &rest options)
  (let ((key nil) (lessp (function nlw--value<)) (reverse nil) (in-place nil))
    (if (and options (null (cdr options)))
        ;; The old form: (sort SEQUENCE PREDICATE), in place.
        (progn (setq lessp (car options)) (setq in-place t))
      (while options
        (unless (cdr options)
          (signal 'error (list "Invalid argument list" (car options))))
        (let ((option (car options)) (value (car (cdr options))))
          (cond ((eq option :key) (setq key value))
                ((eq option :lessp)
                 (if value (setq lessp value)))
                ((eq option :reverse) (setq reverse value))
                ((eq option :in-place) (setq in-place value))
                (t (signal 'error (list "Invalid keyword argument" option)))))
        (setq options (cdr (cdr options)))))
    (cond
     ((vectorp sequence)
      (nlw---sort-vector (if in-place sequence (nlw---copy-vector sequence))
                         key lessp reverse))
     ((listp sequence)
      (let ((v (nlw---vector-of-list sequence)) (i 0))
        (nlw---sort-vector v key lessp reverse)
        (if (not in-place)
            (append v nil)
          (let ((tail sequence))
            (while tail
              (setcar tail (aref v i))
              (setq i (1+ i))
              (setq tail (cdr tail))))
          sequence)))
     (t (signal 'wrong-type-argument (list 'list-or-vector-p sequence))))))

;; String search.

(defun nlw---match-at (needle haystack at fold)
  (let ((i 0) (n (length needle)))
    (while (and (< i n)
                (let ((a (aref needle i)) (b (aref haystack (+ at i))))
                  (or (= a b) (and fold (= (downcase a) (downcase b))))))
      (setq i (1+ i)))
    (= i n)))

(defun nlw--string-search (needle haystack &optional start)
  (unless (stringp needle) (signal 'wrong-type-argument (list 'stringp needle)))
  (unless (stringp haystack)
    (signal 'wrong-type-argument (list 'stringp haystack)))
  (if (null start) (setq start 0)
    (unless (integerp start) (signal 'wrong-type-argument (list 'fixnump start)))
    (if (or (< start 0) (> start (length haystack)))
        (signal 'args-out-of-range (list start))))
  (let ((last (- (length haystack) (length needle))) (found nil))
    (while (and (not found) (<= start last))
      (if (nlw---match-at needle haystack start nil)
          (setq found start)
        (setq start (1+ start))))
    found))

(defun nlw---text (x)
  (cond ((stringp x) x)
        ((symbolp x) (symbol-name x))
        (t (signal 'wrong-type-argument (list 'stringp x)))))

(defun nlw--string-prefix-p (prefix string &optional ignore-case)
  (setq prefix (nlw---text prefix))
  (setq string (nlw---text string))
  (and (<= (length prefix) (length string))
       (nlw---match-at prefix string 0 ignore-case)))

(defun nlw--string-suffix-p (suffix string &optional ignore-case)
  (setq suffix (nlw---text suffix))
  (setq string (nlw---text string))
  (let ((at (- (length string) (length suffix))))
    (and (>= at 0) (nlw---match-at suffix string at ignore-case))))

(defun nlw--string-replace (from to string)
  (unless (stringp from) (signal 'wrong-type-argument (list 'stringp from)))
  (unless (stringp to) (signal 'wrong-type-argument (list 'stringp to)))
  (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
  (if (= (length from) 0) (signal 'wrong-length-argument (list 0)))
  (let ((pieces nil) (start 0) (at nil))
    (while (setq at (nlw--string-search from string start))
      (setq pieces (cons to (cons (substring string start at) pieces)))
      (setq start (+ at (length from))))
    (nlw---concat-list (nreverse (cons (substring string start) pieces)))))

(defun nlw--string-join (strings &optional separator)
  (mapconcat (function identity) strings (or separator "")))

(defun nlw---space-p (c)
  (or (= c 32) (= c 9) (= c 10) (= c 13)))

(defun nlw--string-trim-left (string)
  (let ((i 0) (n (length string)))
    (while (and (< i n) (nlw---space-p (aref string i)))
      (setq i (1+ i)))
    (substring string i)))

(defun nlw--string-trim-right (string)
  (let ((n (length string)))
    (while (and (> n 0) (nlw---space-p (aref string (1- n))))
      (setq n (1- n)))
    (substring string 0 n)))

(defun nlw--string-trim (string)
  (nlw--string-trim-left (nlw--string-trim-right string)))

;; SEPARATORS is taken literally; a regexp declines.
(defun nlw--split-string (string &optional separators omit-nulls)
  (let ((pieces nil) (start 0) (at nil) (n (length string)))
    (if (null separators)
        (let ((i 0))
          (while (< i n)
            (while (and (< i n) (nlw---split-space-p (aref string i)))
              (setq i (1+ i)))
            (setq start i)
            (while (and (< i n) (not (nlw---split-space-p (aref string i))))
              (setq i (1+ i)))
            (if (< start i)
                (setq pieces (cons (substring string start i) pieces)))))
      (let ((i 0))
        (while (< i (length separators))
          (if (memq (aref separators i) '(?. ?* ?+ ?? ?^ ?$ ?\[ ?\\))
              (nlw---decline 18))
          (setq i (1+ i)))
        (if (= (length separators) 0) (nlw---decline 18)))
      (while (setq at (nlw--string-search separators string start))
        (if (not (and omit-nulls (= start at)))
            (setq pieces (cons (substring string start at) pieces)))
        (setq start (+ at (length separators))))
      (if (not (and omit-nulls (= start n)))
          (setq pieces (cons (substring string start) pieces))))
    (nreverse pieces)))

(defun nlw---split-space-p (c)
  (or (= c 32) (= c 9) (= c 10) (= c 11) (= c 12) (= c 13)))

;;; Records and structures

(defun nlw--copy-sequence (x)
  (cond
   ((null x) nil)
   ((consp x)
    (let ((copy nil))
      (while (consp x)
        (setq copy (cons (car x) copy))
        (setq x (cdr x)))
      (unless (null x) (signal 'wrong-type-argument (list 'listp x)))
      (let ((result nil))
        (while copy
          (setq result (cons (car copy) result))
          (setq copy (cdr copy)))
        result)))
   ((vectorp x) (nlw---copy-vector x))
   ((recordp x) (nlw---copy-record x))
   ((stringp x) (concat x))
   (t (signal 'wrong-type-argument (list 'sequencep x)))))

(defun nlw---copy-record (x)
  (let ((copy (make-record (aref x 0) (1- (length x)) nil)) (i 1))
    (while (< i (length x))
      (aset copy i (aref x i))
      (setq i (1+ i)))
    copy))

(defun nlw---struct-check (x tags name)
  (unless (and (recordp x) (memq (aref x 0) tags))
    (signal 'wrong-type-argument (list name x))))

(defun nlw---struct-ref (x tags name index)
  (nlw---struct-check x tags name)
  (aref x index))

(defun nlw---struct-set (x tags name index value)
  (nlw---struct-check x tags name)
  (aset x index value))

;; The keyword arguments of a constructor, checked as `cl-defsubst' does.
(defun nlw---check-keys (args keys)
  (let ((tail args))
    (while tail
      (cond
       ((or (memq (car tail) keys) (eq (car tail) :allow-other-keys))
        (unless (cdr tail)
          (signal 'error (list (format "Missing argument for %s" (car tail)))))
        (setq tail (cdr (cdr tail))))
       ((nlw---plist-get args :allow-other-keys) (setq tail nil))
       (t (signal 'error
                  (list (format "Keyword argument %s not one of %s"
                                (car tail) keys))))))))

(defun nlw---plist-tail (plist key)
  (while (and plist (not (eq (car plist) key)))
    (setq plist (cdr (cdr plist))))
  plist)

(defun nlw---plist-get (plist key)
  (car (cdr (nlw---plist-tail plist key))))

;;; Hash tables

;; A table is an object of type 8 with these slots: 0 test, 1 weakness,
;; 2 keys, 3 values, 4 next, 5 index (bucket heads), 6 count, 7 slots in
;; use so far, 8 free list, 9 the mark of an unused slot.  Entries keep
;; their slot, and a removed slot is filled first, so `maphash' visits
;; them in GNU's order.

(defun nlw---test-code (test)
  (cond ((eq test 'eq) 0) ((eq test 'eql) 1) (t 2)))

(defun nlw---same (code a b)
  (cond ((= code 0) (eq a b)) ((= code 1) (eql a b)) (t (equal a b))))

(defun nlw---bucket (table key)
  (% (nlw---sxhash key (nlw---test-code (nlw---slot table 0)))
     (length (nlw---slot table 5))))

(defun nlw---table-reset (table size)
  (nlw---set-slot table 2 (make-vector size (nlw---slot table 9)))
  (nlw---set-slot table 3 (make-vector size nil))
  (nlw---set-slot table 4 (make-vector size -1))
  (nlw---set-slot table 5 (make-vector (+ size 1) -1))
  (nlw---set-slot table 6 0)
  (nlw---set-slot table 7 0)
  (nlw---set-slot table 8 -1)
  table)

(defun nlw---new-table (test weakness size)
  (let ((table (nlw---new-object 8 10)))
    (nlw---set-slot table 0 test)
    (nlw---set-slot table 1 weakness)
    (nlw---set-slot table 9 (cons nil nil))
    (nlw---table-reset table size)))

(defun nlw--make-hash-table (&rest args)
  (let ((test 'eql) (weakness nil) (size nil) (tail args))
    (while tail
      (unless (cdr tail) (signal 'error (list "Odd number of arguments")))
      (let ((key (car tail)) (value (car (cdr tail))))
        (cond
         ((eq key :test) (setq test value))
         ((eq key :weakness) (setq weakness value))
         ((eq key :size) (setq size value))
         ((memq key '(:rehash-size :rehash-threshold :purecopy)) nil)
         (t (signal 'error (list "Invalid keyword argument" key)))))
      (setq tail (cdr (cdr tail))))
    (unless (memq test '(eq eql equal))
      (signal 'error (list "Invalid hash table test" test)))
    (unless (or (null size) (natnump size))
      (signal 'error (list "Invalid hash table size" size)))
    (if (eq weakness t) (setq weakness 'key-and-value))
    (unless (memq weakness '(nil key value key-or-value key-and-value))
      (signal 'error (list "Invalid hash table weakness" weakness)))
    (nlw---new-table test weakness 8)))

(defun nlw--hash-table-p (x) (nlw---hash-table-object-p x))

(defun nlw---check-table (table)
  (unless (nlw---hash-table-object-p table)
    (signal 'wrong-type-argument (list 'hash-table-p table))))

;; The slot holding KEY, or -1.
(defun nlw---lookup (table key)
  (let* ((code (nlw---test-code (nlw---slot table 0)))
         (keys (nlw---slot table 2))
         (next (nlw---slot table 4))
         (i (aref (nlw---slot table 5) (nlw---bucket table key))))
    (while (and (>= i 0) (not (nlw---same code (aref keys i) key)))
      (setq i (aref next i)))
    i))

(defun nlw--gethash (key table &optional default)
  (nlw---check-table table)
  (let ((i (nlw---lookup table key)))
    (if (< i 0) default (aref (nlw---slot table 3) i))))

(defun nlw---insert (table i key value)
  (let ((bucket (nlw---bucket table key))
        (index (nlw---slot table 5)))
    (aset (nlw---slot table 2) i key)
    (aset (nlw---slot table 3) i value)
    (aset (nlw---slot table 4) i (aref index bucket))
    (aset index bucket i)
    (nlw---set-slot table 6 (1+ (nlw---slot table 6)))))

(defun nlw---grow (table)
  (let* ((keys (nlw---slot table 2))
         (values (nlw---slot table 3))
         (size (length keys))
         (i 0))
    (nlw---table-reset table (* 2 size))
    (while (< i size)
      (nlw---insert table i (aref keys i) (aref values i))
      (setq i (1+ i)))
    (nlw---set-slot table 7 size)))

(defun nlw--puthash (key value table)
  (nlw---check-table table)
  (let ((i (nlw---lookup table key)))
    (if (>= i 0)
        (aset (nlw---slot table 3) i value)
      (if (>= (nlw---slot table 8) 0)
          (progn
            (setq i (nlw---slot table 8))
            (nlw---set-slot table 8 (aref (nlw---slot table 4) i)))
        (if (= (nlw---slot table 7) (length (nlw---slot table 2)))
            (nlw---grow table))
        (setq i (nlw---slot table 7))
        (nlw---set-slot table 7 (1+ i)))
      (nlw---insert table i key value)))
  value)

(defun nlw--remhash (key table)
  (nlw---check-table table)
  (let* ((code (nlw---test-code (nlw---slot table 0)))
         (keys (nlw---slot table 2))
         (next (nlw---slot table 4))
         (index (nlw---slot table 5))
         (bucket (nlw---bucket table key))
         (i (aref index bucket))
         (previous -1))
    (while (and (>= i 0) (not (nlw---same code (aref keys i) key)))
      (setq previous i)
      (setq i (aref next i)))
    (when (>= i 0)
      (if (< previous 0)
          (aset index bucket (aref next i))
        (aset next previous (aref next i)))
      (aset keys i (nlw---slot table 9))
      (aset (nlw---slot table 3) i nil)
      (aset next i (nlw---slot table 8))
      (nlw---set-slot table 8 i)
      (nlw---set-slot table 6 (1- (nlw---slot table 6)))))
  nil)

(defun nlw--clrhash (table)
  (nlw---check-table table)
  (nlw---table-reset table (length (nlw---slot table 2))))

(defun nlw--hash-table-count (table)
  (nlw---check-table table)
  (nlw---slot table 6))

(defun nlw--hash-table-test (table)
  (nlw---check-table table)
  (nlw---slot table 0))

(defun nlw--hash-table-weakness (table)
  (nlw---check-table table)
  (nlw---slot table 1))

(defun nlw--maphash (function table)
  (nlw---check-table table)
  (let ((i 0))
    (while (< i (nlw---slot table 7))
      (let ((key (aref (nlw---slot table 2) i)))
        (unless (eq key (nlw---slot table 9))
          (funcall function key (aref (nlw---slot table 3) i))))
      (setq i (1+ i))))
  nil)

(defun nlw--copy-hash-table (table)
  (nlw---check-table table)
  (let ((copy (nlw---new-object 8 10)) (i 0))
    (while (< i 10)
      (nlw---set-slot copy i (nlw---slot table i))
      (setq i (1+ i)))
    (setq i 2)
    (while (< i 6)
      (nlw---set-slot copy i (nlw---copy-vector (nlw---slot table i)))
      (setq i (1+ i)))
    copy))

(defun nlw---copy-vector (vector)
  (let ((copy (make-vector (length vector) nil)) (i 0))
    (while (< i (length vector))
      (aset copy i (aref vector i))
      (setq i (1+ i)))
    copy))

(defun nlw--hash-table-keys (table)
  (let ((keys nil))
    (nlw--maphash (lambda (k _) (setq keys (cons k keys))) table)
    keys))

(defun nlw--hash-table-values (table)
  (let ((values nil))
    (nlw--maphash (lambda (_ v) (setq values (cons v values))) table)
    values))

;;; nelisp-wasm-lisp-prelude.el ends here
