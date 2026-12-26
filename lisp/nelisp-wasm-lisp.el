;;; nelisp-wasm-lisp.el --- Emacs Lisp subset to wasm32 -*- lexical-binding: t; -*-

;;; Commentary:

;; Doc 192 §8.  The wasm back end of the AOT compiler works on raw
;; machine words.  This front end lowers a subset of Emacs Lisp to that
;; input, with tagged values, and puts the runtime it needs into the
;; same module.  It uses the compiler only through its public entry
;; `nelisp-aot-compile-to-object'.
;;
;; Words: a fixnum N is (N << 2) | 1, so the range is GNU's; every other
;; value is the address of an 8-byte-aligned object whose first u64 is
;; its type.  Constants live in one static data segment.
;;
;; Anything outside the subset is refused at compile time
;; (`nelisp-wasm-lisp-unsupported').  A case only visible at run time
;; (integer overflow, for one) calls the host import `nlw_decline', which
;; must not return.  Memory is never reclaimed.

;;; Code:

(require 'cl-lib)
(require 'nelisp-aot-compiler)

(define-error 'nelisp-wasm-lisp-unsupported "Not in the wasm Lisp subset")

(defconst nelisp-wasm-lisp--base 4096
  "Address of the static data; the compiler's wasm static data base.")
(defconst nelisp-wasm-lisp--nil 4096)
(defconst nelisp-wasm-lisp--t 4128)
(defconst nelisp-wasm-lisp--obarray 4160 "Cell: list of all symbols.")
(defconst nelisp-wasm-lisp--catches 4168 "Cell: list of active catch tags.")

(defconst nelisp-wasm-lisp--type-symbol 1)
(defconst nelisp-wasm-lisp--type-cons 2)
(defconst nelisp-wasm-lisp--type-string 3)
(defconst nelisp-wasm-lisp--type-vector 4)
(defconst nelisp-wasm-lisp--type-closure 5)

;;; Static data

(defvar nelisp-wasm-lisp--bytes nil "Static data, newest u64 first.")
(defvar nelisp-wasm-lisp--size 0)
(defvar nelisp-wasm-lisp--objects nil "Host object -> static address.")
(defvar nelisp-wasm-lisp--patches nil "Address -> u64 overriding an earlier word.")
(defvar nelisp-wasm-lisp--symbols nil "Static symbol addresses, newest first.")

(defun nelisp-wasm-lisp--words (&rest words)
  "Append WORDS to the static data and return the address of the first."
  (let ((address (+ nelisp-wasm-lisp--base nelisp-wasm-lisp--size)))
    (dolist (word words)
      (push word nelisp-wasm-lisp--bytes)
      (setq nelisp-wasm-lisp--size (+ nelisp-wasm-lisp--size 8)))
    address))

(defun nelisp-wasm-lisp--patch (address word)
  (puthash address word nelisp-wasm-lisp--patches))

(defun nelisp-wasm-lisp--fixnum (n)
  (unless (and (integerp n) (<= (- (expt 2 61)) n) (< n (expt 2 61)))
    (signal 'nelisp-wasm-lisp-unsupported (list :number n)))
  (+ (* n 4) 1))

(defun nelisp-wasm-lisp--string (s)
  "Return the address of a static string object holding S."
  (or (gethash s nelisp-wasm-lisp--objects)
      (let ((chars (append s nil)) words)
        (when (cl-some (lambda (c) (> c #x10ffff)) chars)
          (signal 'nelisp-wasm-lisp-unsupported (list :raw-byte-string s)))
        (while chars
          (let ((low (pop chars))
                (high (or (pop chars) 0)))
            (push (logior low (ash high 32)) words)))
        (puthash s (apply #'nelisp-wasm-lisp--words
                          nelisp-wasm-lisp--type-string (length s) (nreverse words))
                 nelisp-wasm-lisp--objects))))

(defun nelisp-wasm-lisp--symbol (symbol)
  "Return the address of the static symbol object for SYMBOL."
  (cond
   ((eq symbol nil) nelisp-wasm-lisp--nil)
   ((eq symbol t) nelisp-wasm-lisp--t)
   ((gethash symbol nelisp-wasm-lisp--objects))
   (t
    (unless (intern-soft symbol)
      (signal 'nelisp-wasm-lisp-unsupported (list :uninterned-symbol symbol)))
    (let* ((name (nelisp-wasm-lisp--string (symbol-name symbol)))
           (address (nelisp-wasm-lisp--words
                     nelisp-wasm-lisp--type-symbol name
                     (if (keywordp symbol) 0 0) nelisp-wasm-lisp--nil)))
      (puthash symbol address nelisp-wasm-lisp--objects)
      (push address nelisp-wasm-lisp--symbols)
      (when (keywordp symbol)
        (nelisp-wasm-lisp--patch (+ address 16) address))
      ;; The condition names `condition-case' matches against.
      (when (get symbol 'error-conditions)
        (nelisp-wasm-lisp--patch
         (+ address 24) (nelisp-wasm-lisp--constant (get symbol 'error-conditions))))
      address))))

(defun nelisp-wasm-lisp--constant (value)
  "Return the tagged word for the constant VALUE."
  (cond
   ((integerp value) (nelisp-wasm-lisp--fixnum value))
   ((symbolp value) (nelisp-wasm-lisp--symbol value))
   ((stringp value) (nelisp-wasm-lisp--string value))
   ((gethash value nelisp-wasm-lisp--objects))
   ((consp value)
    (let ((address (nelisp-wasm-lisp--words
                    nelisp-wasm-lisp--type-cons
                    nelisp-wasm-lisp--nil nelisp-wasm-lisp--nil)))
      (puthash value address nelisp-wasm-lisp--objects)
      (nelisp-wasm-lisp--patch (+ address 8) (nelisp-wasm-lisp--constant (car value)))
      (nelisp-wasm-lisp--patch (+ address 16) (nelisp-wasm-lisp--constant (cdr value)))
      address))
   ((vectorp value)
    (let ((address (apply #'nelisp-wasm-lisp--words
                          nelisp-wasm-lisp--type-vector (length value)
                          (make-list (length value) nelisp-wasm-lisp--nil))))
      (puthash value address nelisp-wasm-lisp--objects)
      (dotimes (i (length value))
        (nelisp-wasm-lisp--patch (+ address 16 (* 8 i))
                                 (nelisp-wasm-lisp--constant (aref value i))))
      address))
   (t (signal 'nelisp-wasm-lisp-unsupported (list :constant value)))))

(defun nelisp-wasm-lisp--reset ()
  (setq nelisp-wasm-lisp--bytes nil
        nelisp-wasm-lisp--size 0
        nelisp-wasm-lisp--symbols nil
        nelisp-wasm-lisp--objects (make-hash-table :test 'eq)
        nelisp-wasm-lisp--patches (make-hash-table))
  ;; nil and t sit at fixed addresses, then the two cells.
  (nelisp-wasm-lisp--words nelisp-wasm-lisp--type-symbol 0
                           nelisp-wasm-lisp--nil nelisp-wasm-lisp--nil)
  (nelisp-wasm-lisp--words nelisp-wasm-lisp--type-symbol 0
                           nelisp-wasm-lisp--t nelisp-wasm-lisp--nil)
  (nelisp-wasm-lisp--words nelisp-wasm-lisp--nil nelisp-wasm-lisp--nil)
  (nelisp-wasm-lisp--patch 4104 (nelisp-wasm-lisp--string "nil"))
  (nelisp-wasm-lisp--patch 4136 (nelisp-wasm-lisp--string "t"))
  (push nelisp-wasm-lisp--nil nelisp-wasm-lisp--symbols)
  (push nelisp-wasm-lisp--t nelisp-wasm-lisp--symbols))

(defun nelisp-wasm-lisp--blob ()
  "Return the static data as a unibyte string."
  (let ((list nelisp-wasm-lisp--nil))
    (dolist (symbol nelisp-wasm-lisp--symbols)
      (setq list (nelisp-wasm-lisp--words nelisp-wasm-lisp--type-cons symbol list)))
    (nelisp-wasm-lisp--patch nelisp-wasm-lisp--obarray list))
  (let ((out (make-string nelisp-wasm-lisp--size 0))
        (address nelisp-wasm-lisp--base)
        (i 0))
    (dolist (word (reverse nelisp-wasm-lisp--bytes))
      (let ((word (gethash address nelisp-wasm-lisp--patches word)))
        (dotimes (k 8)
          (aset out (+ i k) (logand (ash word (* -8 k)) 255))))
      (setq i (+ i 8) address (+ address 8)))
    (apply #'unibyte-string (append out nil))))

;;; Runtime (written in the compiler's wasm input)

(defconst nelisp-wasm-lisp--runtime
  `((defun nlw-decline (p-code)
      (extern-call nlw_decline p-code))
    (defun nlw-type (p-x)
      (if (= (logand p-x 3) 1) 0 (ptr-read-u64 p-x 0)))
    (defun nlw-bool (p-b)
      (if p-b ,nelisp-wasm-lisp--t ,nelisp-wasm-lisp--nil))
    (defun nlw-alloc3 (p-a p-b p-c)
      (let ((p (alloc-bytes 24 8)))
        (seq (ptr-write-u64 p 0 p-a)
             (ptr-write-u64 p 8 p-b)
             (ptr-write-u64 p 16 p-c)
             p)))
    (defun nlw-cons (p-a p-d)
      (nlw-alloc3 ,nelisp-wasm-lisp--type-cons p-a p-d))
    ;; Errors: throw on the reserved raw tag 0, which no Lisp word equals.
    (defun nlw-signal (p-symbol p-data)
      (throw 0 (nlw-cons ,nelisp-wasm-lisp--nil (nlw-cons p-symbol p-data))))
    (defun nlw-error1 (p-symbol p-a)
      (nlw-signal p-symbol (nlw-cons p-a ,nelisp-wasm-lisp--nil)))
    (defun nlw-error2 (p-symbol p-a p-b)
      (nlw-signal p-symbol (nlw-cons p-a (nlw-cons p-b ,nelisp-wasm-lisp--nil)))))
  "Runtime functions every module needs.")

(defun nelisp-wasm-lisp--wta (predicate value)
  "DSL form signalling (wrong-type-argument PREDICATE VALUE)."
  `(nlw-error2 ,(nelisp-wasm-lisp--symbol 'wrong-type-argument)
               ,(nelisp-wasm-lisp--symbol predicate) ,value))

(defun nelisp-wasm-lisp--data-runtime ()
  "Runtime functions for conses, vectors, symbols and integers."
  (let ((nil* nelisp-wasm-lisp--nil)
        (cons* nelisp-wasm-lisp--type-cons)
        (vec nelisp-wasm-lisp--type-vector)
        (str nelisp-wasm-lisp--type-string)
        (sym nelisp-wasm-lisp--type-symbol))
    `((defun nlw-consp (p-x) (nlw-bool (= (nlw-type p-x) ,cons*)))
      (defun nlw-listp (p-x)
        (if (= p-x ,nil*) ,nelisp-wasm-lisp--t (nlw-consp p-x)))
      (defun nlw-car (p-x)
        (if (= p-x ,nil*) ,nil*
          (if (= (nlw-type p-x) ,cons*) (ptr-read-u64 p-x 8)
            ,(nelisp-wasm-lisp--wta 'listp 'p-x))))
      (defun nlw-cdr (p-x)
        (if (= p-x ,nil*) ,nil*
          (if (= (nlw-type p-x) ,cons*) (ptr-read-u64 p-x 16)
            ,(nelisp-wasm-lisp--wta 'listp 'p-x))))
      (defun nlw-car-safe (p-x)
        (if (= (nlw-type p-x) ,cons*) (ptr-read-u64 p-x 8) ,nil*))
      (defun nlw-cdr-safe (p-x)
        (if (= (nlw-type p-x) ,cons*) (ptr-read-u64 p-x 16) ,nil*))
      (defun nlw-setcar (p-x p-v)
        (if (= (nlw-type p-x) ,cons*)
            (seq (ptr-write-u64 p-x 8 p-v) p-v)
          ,(nelisp-wasm-lisp--wta 'consp 'p-x)))
      (defun nlw-setcdr (p-x p-v)
        (if (= (nlw-type p-x) ,cons*)
            (seq (ptr-write-u64 p-x 16 p-v) p-v)
          ,(nelisp-wasm-lisp--wta 'consp 'p-x)))
      ;; Integers.
      (defun nlw-int (p-x p-predicate)
        (if (= (logand p-x 3) 1) (sar p-x 2)
          (nlw-error2 ,(nelisp-wasm-lisp--symbol 'wrong-type-argument)
                      p-predicate p-x)))
      (defun nlw-num (p-x)
        (nlw-int p-x ,(nelisp-wasm-lisp--symbol 'number-or-marker-p)))
      (defun nlw-imarker (p-x)
        (nlw-int p-x ,(nelisp-wasm-lisp--symbol 'integer-or-marker-p)))
      (defun nlw-box (p-n)
        (if (= (sar (shl p-n 2) 2) p-n)
            (+ (shl p-n 2) 1)
          (nlw-decline 1)))
      (defun nlw-add (p-a p-b) (let ((a (nlw-num p-a))) (nlw-box (+ a (nlw-num p-b)))))
      (defun nlw-sub (p-a p-b) (let ((a (nlw-num p-a))) (nlw-box (- a (nlw-num p-b)))))
      (defun nlw-mul (p-a p-b)
        (let ((a (nlw-num p-a)))
          (let ((b (nlw-num p-b)))
            (let ((r (* a b)))
              (seq (if (= a 0) 0 (if (= (/ r a) b) 0 (nlw-decline 1)))
                   (nlw-box r))))))
      (defun nlw-nonzero (p-n)
        (if (= p-n 0)
            (nlw-signal ,(nelisp-wasm-lisp--symbol 'arith-error) ,nil*)
          p-n))
      (defun nlw-div (p-a p-b)
        (let ((a (nlw-num p-a))) (nlw-box (/ a (nlw-nonzero (nlw-num p-b))))))
      (defun nlw-rem (p-a p-b)
        (let ((a (nlw-imarker p-a)))
          (let ((b (nlw-nonzero (nlw-imarker p-b))))
            (nlw-box (- a (* (/ a b) b))))))
      (defun nlw-mod (p-a p-b)
        (let ((a (nlw-num p-a)))
          (let ((b (nlw-nonzero (nlw-num p-b))))
            (nlw-box (mod a b)))))
      (defun nlw-eqn (p-a p-b) (let ((a (nlw-num p-a))) (nlw-bool (= a (nlw-num p-b)))))
      (defun nlw-lt (p-a p-b) (let ((a (nlw-num p-a))) (nlw-bool (< a (nlw-num p-b)))))
      (defun nlw-gt (p-a p-b) (let ((a (nlw-num p-a))) (nlw-bool (> a (nlw-num p-b)))))
      (defun nlw-le (p-a p-b) (let ((a (nlw-num p-a))) (nlw-bool (<= a (nlw-num p-b)))))
      (defun nlw-ge (p-a p-b) (let ((a (nlw-num p-a))) (nlw-bool (>= a (nlw-num p-b)))))
      (defun nlw-max (p-a p-b)
        (let ((a (nlw-num p-a))) (if (< a (nlw-num p-b)) p-b p-a)))
      (defun nlw-min (p-a p-b)
        (let ((a (nlw-num p-a))) (if (> a (nlw-num p-b)) p-b p-a)))
      (defun nlw-logand (p-a p-b)
        (let ((a (nlw-imarker p-a))) (nlw-box (logand a (nlw-imarker p-b)))))
      (defun nlw-logior (p-a p-b)
        (let ((a (nlw-imarker p-a))) (nlw-box (logior a (nlw-imarker p-b)))))
      (defun nlw-logxor (p-a p-b)
        (let ((a (nlw-imarker p-a))) (nlw-box (logxor a (nlw-imarker p-b)))))
      (defun nlw-integerp (p-x) (nlw-bool (= (logand p-x 3) 1)))
      (defun nlw-natnump (p-x)
        (if (= (logand p-x 3) 1) (nlw-bool (>= (sar p-x 2) 0)) ,nil*))
      ;; Equality.
      (defun nlw-equal-words (p-a p-b p-n p-offset)
        (let ((i 0) (ok 1))
          (seq
           (while (if (< i p-n) ok 0)
             (seq
              (setq ok (nlw-equal-p (ptr-read-u64 p-a (+ p-offset (* 8 i)))
                                    (ptr-read-u64 p-b (+ p-offset (* 8 i)))))
              (setq i (+ i 1))))
           ok)))
      (defun nlw-string-equal-p (p-a p-b)
        (let ((n (ptr-read-u64 p-a 8)) (i 0) (ok 1))
          (seq
           (if (= n (ptr-read-u64 p-b 8)) 0 (setq ok 0))
           (while (if (< i n) ok 0)
             (seq
              (if (= (ptr-read-u32 p-a (+ 16 (* 4 i)))
                     (ptr-read-u32 p-b (+ 16 (* 4 i))))
                  0 (setq ok 0))
              (setq i (+ i 1))))
           ok)))
      (defun nlw-equal-p (p-a p-b)
        (if (= p-a p-b) 1
          (let ((type (nlw-type p-a)))
            (if (= type (nlw-type p-b))
                (if (= type ,cons*)
                    (if (nlw-equal-p (ptr-read-u64 p-a 8) (ptr-read-u64 p-b 8))
                        (nlw-equal-p (ptr-read-u64 p-a 16) (ptr-read-u64 p-b 16))
                      0)
                  (if (= type ,str) (nlw-string-equal-p p-a p-b)
                    (if (= type ,vec)
                        (if (= (ptr-read-u64 p-a 8) (ptr-read-u64 p-b 8))
                            (nlw-equal-words p-a p-b (ptr-read-u64 p-a 8) 16)
                          0)
                      0)))
              0))))
      (defun nlw-equal (p-a p-b) (nlw-bool (nlw-equal-p p-a p-b)))
      ;; Vectors and sequences.
      (defun nlw-make-vector-n (p-n)
        (let ((v (alloc-bytes (+ 16 (* 8 p-n)) 8)))
          (seq (ptr-write-u64 v 0 ,vec) (ptr-write-u64 v 8 p-n) v)))
      (defun nlw-make-vector (p-len p-init)
        (let ((n (if (= (logand p-len 3) 1) (sar p-len 2) -1)))
          (seq
           (if (< n 0) ,(nelisp-wasm-lisp--wta 'wholenump 'p-len) 0)
           (if (> n 16777216) (nlw-decline 3) 0)
           (let ((v (nlw-make-vector-n n)) (i 0))
             (seq (while (< i n)
                    (seq (ptr-write-u64 v (+ 16 (* 8 i)) p-init)
                         (setq i (+ i 1))))
                  v)))))
      (defun nlw-vector-index (p-v p-i)
        (let ((i (nlw-int p-i ,(nelisp-wasm-lisp--symbol 'fixnump))))
          (if (if (< i 0) 1 (>= i (ptr-read-u64 p-v 8)))
              (nlw-error2 ,(nelisp-wasm-lisp--symbol 'args-out-of-range) p-v p-i)
            i)))
      (defun nlw-aref (p-v p-i)
        (let ((type (nlw-type p-v)))
          (if (= type ,vec)
              (let ((i (nlw-vector-index p-v p-i)))
                (ptr-read-u64 p-v (+ 16 (* 8 i))))
            (if (= type ,str)
                (let ((i (nlw-vector-index p-v p-i)))
                  (+ (shl (ptr-read-u32 p-v (+ 16 (* 4 i))) 2) 1))
              ,(nelisp-wasm-lisp--wta 'arrayp 'p-v)))))
      (defun nlw-aset (p-v p-i p-x)
        (let ((type (nlw-type p-v)))
          (if (= type ,vec)
              (let ((i (nlw-vector-index p-v p-i)))
                (seq (ptr-write-u64 p-v (+ 16 (* 8 i)) p-x) p-x))
            (if (= type ,str) (nlw-decline 4)
              ,(nelisp-wasm-lisp--wta 'arrayp 'p-v)))))
      (defun nlw-list-length (p-x)
        (let ((tail p-x) (n 0))
          (seq
           (while (= (nlw-type tail) ,cons*)
             (seq (setq tail (ptr-read-u64 tail 16)) (setq n (+ n 1))))
           (if (= tail ,nil*) n ,(nelisp-wasm-lisp--wta 'listp 'tail)))))
      (defun nlw-length (p-x)
        (if (= p-x ,nil*) 1
          (let ((type (nlw-type p-x)))
            (if (= type ,cons*) (nlw-box (nlw-list-length p-x))
              (if (if (= type ,vec) 1 (= type ,str))
                  (nlw-box (ptr-read-u64 p-x 8))
                ,(nelisp-wasm-lisp--wta 'sequencep 'p-x))))))
      (defun nlw-nthcdr (p-n p-list)
        (let ((n (nlw-int p-n ,(nelisp-wasm-lisp--symbol 'integerp)))
              (tail p-list))
          (seq
           (while (if (> n 0) (if (= tail ,nil*) 0 1) 0)
             (seq (setq tail (nlw-cdr tail)) (setq n (- n 1))))
           tail)))
      (defun nlw-nth (p-n p-list) (nlw-car (nlw-nthcdr p-n p-list)))
      (defun nlw-reverse-onto (p-list p-acc)
        (let ((tail p-list) (acc p-acc))
          (seq
           (while (= (nlw-type tail) ,cons*)
             (seq (setq acc (nlw-cons (ptr-read-u64 tail 8) acc))
                  (setq tail (ptr-read-u64 tail 16))))
           (if (= tail ,nil*) acc ,(nelisp-wasm-lisp--wta 'listp 'tail)))))
      (defun nlw-reverse (p-x)
        (if (= (nlw-type p-x) ,vec)
            (let ((n (ptr-read-u64 p-x 8)) (i 0))
              (let ((v (nlw-make-vector-n n)))
                (seq (while (< i n)
                       (seq (ptr-write-u64 v (+ 16 (* 8 i))
                                           (ptr-read-u64 p-x (+ 16 (* 8 (- (- n 1) i)))))
                            (setq i (+ i 1))))
                     v)))
          (if (= (nlw-type p-x) ,str) (nlw-decline 4)
            (nlw-reverse-onto p-x ,nil*))))
      (defun nlw-nreverse (p-list)
        (let ((tail p-list) (acc ,nil*) (next 0))
          (if (if (= p-list ,nil*) 0 (if (= (nlw-type p-list) ,cons*) 0 1))
              (nlw-decline 4)
            (seq
             (while (= (nlw-type tail) ,cons*)
               (seq (setq next (ptr-read-u64 tail 16))
                    (ptr-write-u64 tail 16 acc)
                    (setq acc tail)
                    (setq tail next)))
             (if (= tail ,nil*) acc ,(nelisp-wasm-lisp--wta 'listp 'tail))))))
      ;; Two-argument `append': copy the first list onto the second.
      (defun nlw-append (p-a p-b)
        (if (= p-a ,nil*) p-b
          (if (= (nlw-type p-a) ,cons*)
              (nlw-cons (ptr-read-u64 p-a 8) (nlw-append (ptr-read-u64 p-a 16) p-b))
            (if (if (= (nlw-type p-a) ,vec) 1 (= (nlw-type p-a) ,str))
                (nlw-decline 4)
              ,(nelisp-wasm-lisp--wta 'sequencep 'p-a)))))
      (defun nlw-memq (p-x p-list)
        (let ((tail p-list))
          (seq
           (while (if (= (nlw-type tail) ,cons*)
                      (if (= (ptr-read-u64 tail 8) p-x) 0 1)
                    0)
             (setq tail (ptr-read-u64 tail 16)))
           (if (= (nlw-type tail) ,cons*) tail
             (if (= tail ,nil*) ,nil* ,(nelisp-wasm-lisp--wta 'listp 'p-list))))))
      (defun nlw-member (p-x p-list)
        (let ((tail p-list))
          (seq
           (while (if (= (nlw-type tail) ,cons*)
                      (if (nlw-equal-p (ptr-read-u64 tail 8) p-x) 0 1)
                    0)
             (setq tail (ptr-read-u64 tail 16)))
           (if (= (nlw-type tail) ,cons*) tail
             (if (= tail ,nil*) ,nil* ,(nelisp-wasm-lisp--wta 'listp 'p-list))))))
      (defun nlw-assq (p-key p-list)
        (let ((tail p-list) (found ,nil*))
          (seq
           (while (if (= (nlw-type tail) ,cons*) (= found ,nil*) 0)
             (seq
              (if (= (nlw-type (ptr-read-u64 tail 8)) ,cons*)
                  (if (= (ptr-read-u64 (ptr-read-u64 tail 8) 8) p-key)
                      (setq found (ptr-read-u64 tail 8)) 0)
                0)
              (setq tail (ptr-read-u64 tail 16))))
           (if (= found ,nil*)
               (if (= tail ,nil*) ,nil* ,(nelisp-wasm-lisp--wta 'listp 'p-list))
             found))))
      (defun nlw-assoc (p-key p-list)
        (let ((tail p-list) (found ,nil*))
          (seq
           (while (if (= (nlw-type tail) ,cons*) (= found ,nil*) 0)
             (seq
              (if (= (nlw-type (ptr-read-u64 tail 8)) ,cons*)
                  (if (nlw-equal-p (ptr-read-u64 (ptr-read-u64 tail 8) 8) p-key)
                      (setq found (ptr-read-u64 tail 8)) 0)
                0)
              (setq tail (ptr-read-u64 tail 16))))
           (if (= found ,nil*)
               (if (= tail ,nil*) ,nil* ,(nelisp-wasm-lisp--wta 'listp 'p-list))
             found))))
      ;; Symbols.
      (defun nlw-symbolp (p-x) (nlw-bool (= (nlw-type p-x) ,sym)))
      (defun nlw-need-symbol (p-x)
        (if (= (nlw-type p-x) ,sym) p-x ,(nelisp-wasm-lisp--wta 'symbolp 'p-x)))
      (defun nlw-boundp (p-s)
        (nlw-bool (if (= (ptr-read-u64 (nlw-need-symbol p-s) 16) 0) 0 1)))
      (defun nlw-symbol-value (p-s)
        (let ((v (ptr-read-u64 (nlw-need-symbol p-s) 16)))
          (if (= v 0) (nlw-error1 ,(nelisp-wasm-lisp--symbol 'void-variable) p-s) v)))
      (defun nlw-set (p-s p-v)
        (let ((s (nlw-need-symbol p-s)))
          (seq (if (if (= s ,nil*) 1 (= s ,nelisp-wasm-lisp--t))
                   (nlw-error1 ,(nelisp-wasm-lisp--symbol 'setting-constant) s)
                 0)
               (ptr-write-u64 s 16 p-v)
               p-v))))))

;;; Primitives visible to source programs

(defconst nelisp-wasm-lisp--primitives
  '((car 1 nlw-car) (cdr 1 nlw-cdr) (car-safe 1 nlw-car-safe)
    (cdr-safe 1 nlw-cdr-safe) (cons 2 nlw-cons) (setcar 2 nlw-setcar)
    (setcdr 2 nlw-setcdr) (consp 1 nlw-consp) (listp 1 nlw-listp)
    (integerp 1 nlw-integerp) (fixnump 1 nlw-integerp) (numberp 1 nlw-integerp)
    (natnump 1 nlw-natnump) (symbolp 1 nlw-symbolp)
    (equal 2 nlw-equal) (aref 2 nlw-aref) (aset 3 nlw-aset)
    (length 1 nlw-length) (nth 2 nlw-nth) (nthcdr 2 nlw-nthcdr)
    (reverse 1 nlw-reverse) (nreverse 1 nlw-nreverse)
    (memq 2 nlw-memq) (member 2 nlw-member) (assq 2 nlw-assq)
    (assoc 2 nlw-assoc) (symbol-value 1 nlw-symbol-value) (set 2 nlw-set)
    (% 2 nlw-rem) (mod 2 nlw-mod) (boundp 1 nlw-boundp))
  "Primitives with a fixed argument count: (NAME ARITY RUNTIME-FUNCTION).")

(defconst nelisp-wasm-lisp--folds
  '((+ nlw-add 0) (* nlw-mul 1) (- nlw-sub nil) (/ nlw-div nil)
    (max nlw-max nil) (min nlw-min nil)
    (logand nlw-logand -1) (logior nlw-logior 0) (logxor nlw-logxor 0))
  "Variadic arithmetic: (NAME BINARY-FUNCTION IDENTITY).")

(defconst nelisp-wasm-lisp--comparisons
  '((= . nlw-eqn) (< . nlw-lt) (> . nlw-gt) (<= . nlw-le) (>= . nlw-ge)))

;;; Compiler

(defvar nelisp-wasm-lisp--functions nil "Alist NAME -> (MANGLED . ARGLIST).")
(defvar nelisp-wasm-lisp--lambdas nil "Lifted DSL defuns.")
(defvar nelisp-wasm-lisp--counter 0)
(defvar nelisp-wasm-lisp--specials nil "Variables the program declared with `defvar'.")

(defun nelisp-wasm-lisp--fresh (stem)
  (intern (format "nlw-%s%d" stem (cl-incf nelisp-wasm-lisp--counter))))

(defun nelisp-wasm-lisp--unsupported (&rest what)
  (signal 'nelisp-wasm-lisp-unsupported what))

(defun nelisp-wasm-lisp--bind (values env function)
  "Bind each of VALUES (DSL forms) to a fresh local, left to right.
Call FUNCTION with the local names and return the resulting DSL form."
  (ignore env)
  (let ((names (mapcar (lambda (_) (nelisp-wasm-lisp--fresh "a")) values)))
    (cl-labels ((wrap (names values body)
                  (if names
                      `(let ((,(car names) ,(car values)))
                         ,(wrap (cdr names) (cdr values) body))
                    body)))
      (wrap names values (funcall function names)))))

(defun nelisp-wasm-lisp--list (values)
  "DSL form consing the DSL forms VALUES into a list."
  (if values
      `(nlw-cons ,(car values) ,(nelisp-wasm-lisp--list (cdr values)))
    nelisp-wasm-lisp--nil))

(defun nelisp-wasm-lisp--body (forms env)
  (cond ((null forms) nelisp-wasm-lisp--nil)
        ((null (cdr forms)) (nelisp-wasm-lisp--expr (car forms) env))
        (t `(seq ,@(mapcar (lambda (f) (nelisp-wasm-lisp--expr f env)) forms)))))

(defun nelisp-wasm-lisp--truth (form env)
  "DSL condition that is non-zero when FORM is non-nil."
  `(if (= ,(nelisp-wasm-lisp--expr form env) ,nelisp-wasm-lisp--nil) 0 1))

(defun nelisp-wasm-lisp--variable (symbol env)
  (cond
   ((or (null symbol) (eq symbol t) (keywordp symbol))
    (nelisp-wasm-lisp--symbol symbol))
   ((assq symbol env) (cdr (assq symbol env)))
   (t `(nlw-symbol-value ,(nelisp-wasm-lisp--symbol symbol)))))

(defun nelisp-wasm-lisp--set (symbol value env)
  "DSL form storing the DSL form VALUE into the variable SYMBOL."
  (let ((place (cdr (assq symbol env))))
    (cond
     ((or (null symbol) (eq symbol t) (keywordp symbol))
      `(nlw-set ,(nelisp-wasm-lisp--symbol symbol) ,value))
     ((null place) `(nlw-set ,(nelisp-wasm-lisp--symbol symbol) ,value))
     (t `(seq (setq ,place ,value) ,place)))))

(defun nelisp-wasm-lisp--specialp (symbol)
  (or (memq symbol nelisp-wasm-lisp--specials) (special-variable-p symbol)))

(defun nelisp-wasm-lisp--dynamic-bind (symbol value body)
  "DSL form running BODY with SYMBOL's value cell holding the word VALUE."
  (let ((cell (+ (nelisp-wasm-lisp--symbol symbol) 16))
        (old (nelisp-wasm-lisp--fresh "old")))
    `(let ((,old (ptr-read-u64 ,cell 0)))
       (seq (ptr-write-u64 ,cell 0 ,value)
            (unwind-protect ,body (ptr-write-u64 ,cell 0 ,old))))))

(defun nelisp-wasm-lisp--let (bindings body env sequential)
  (if (and sequential (cdr bindings))
      (nelisp-wasm-lisp--let
       (list (car bindings))
       (list (cons 'let* (cons (cdr bindings) body))) env nil)
    (let ((inner env) names values dynamic)
      (dolist (binding bindings)
        (let ((var (if (consp binding) (car binding) binding))
              (value (if (consp binding)
                         (nelisp-wasm-lisp--expr (cadr binding) env)
                       nelisp-wasm-lisp--nil))
              (name (nelisp-wasm-lisp--fresh "v")))
          (push name names)
          (push value values)
          (if (nelisp-wasm-lisp--specialp var)
              (push (cons var name) dynamic)
            (push (cons var name) inner))))
      ;; A dynamic variable is never read from a local of an outer scope.
      (dolist (d dynamic)
        (setq inner (assq-delete-all (car d) (copy-sequence inner))))
      (let ((form (nelisp-wasm-lisp--body body inner)))
        (dolist (d dynamic)
          (setq form (nelisp-wasm-lisp--dynamic-bind (car d) (cdr d) form)))
        ;; Innermost last, so that the values are evaluated left to right.
        (cl-mapc (lambda (name value)
                   (setq form `(let ((,name ,value)) ,form)))
                 names values)
        form))))

(defun nelisp-wasm-lisp--cond (clauses env)
  (if (null clauses)
      nelisp-wasm-lisp--nil
    (pcase-let ((`(,test . ,body) (car clauses)))
      (if body
          `(if ,(nelisp-wasm-lisp--truth test env)
               ,(nelisp-wasm-lisp--body body env)
             ,(nelisp-wasm-lisp--cond (cdr clauses) env))
        (nelisp-wasm-lisp--or (list test (cons 'cond (cdr clauses))) env)))))

(defun nelisp-wasm-lisp--or (forms env)
  (cond ((null forms) nelisp-wasm-lisp--nil)
        ((null (cdr forms)) (nelisp-wasm-lisp--expr (car forms) env))
        (t (let ((value (nelisp-wasm-lisp--fresh "o")))
             `(let ((,value ,(nelisp-wasm-lisp--expr (car forms) env)))
                (if (= ,value ,nelisp-wasm-lisp--nil)
                    ,(nelisp-wasm-lisp--or (cdr forms) env)
                  ,value))))))

(defun nelisp-wasm-lisp--and (forms env)
  (cond ((null forms) nelisp-wasm-lisp--t)
        ((null (cdr forms)) (nelisp-wasm-lisp--expr (car forms) env))
        (t `(if ,(nelisp-wasm-lisp--truth (car forms) env)
                ,(nelisp-wasm-lisp--and (cdr forms) env)
              ,nelisp-wasm-lisp--nil))))

(defun nelisp-wasm-lisp--call (head args env)
  "Compile a call of the named function HEAD."
  (let ((user (assq head nelisp-wasm-lisp--functions))
        (prim (assq head nelisp-wasm-lisp--primitives))
        (fold (assq head nelisp-wasm-lisp--folds))
        (values (mapcar (lambda (a) (nelisp-wasm-lisp--expr a env)) args))
        (count (length args)))
    (cl-flet ((arity (ok) (unless ok (nelisp-wasm-lisp--unsupported
                                      :arity head count))))
      (cond
       (user
        (let ((arglist (cddr user)))
          (arity (= count (length arglist)))
          `(,(cadr user) ,@values)))
       (prim
        (arity (= count (nth 1 prim)))
        `(,(nth 2 prim) ,@values))
       ((memq head '(null not))
        (arity (= count 1))
        `(nlw-bool (= ,(car values) ,nelisp-wasm-lisp--nil)))
       ((memq head '(eq eql))
        (arity (= count 2))
        `(nlw-bool (= ,(car values) ,(cadr values))))
       ((eq head 'atom)
        (arity (= count 1))
        `(nlw-bool (= (nlw-consp ,(car values)) ,nelisp-wasm-lisp--nil)))
       ((eq head 'vectorp)
        (arity (= count 1))
        `(nlw-bool (= (nlw-type ,(car values)) ,nelisp-wasm-lisp--type-vector)))
       ((eq head 'stringp)
        (arity (= count 1))
        `(nlw-bool (= (nlw-type ,(car values)) ,nelisp-wasm-lisp--type-string)))
       (fold
        (let ((function (nth 1 fold))
              (identity (nth 2 fold)))
          (cond
           ((= count 0)
            (arity identity)
            (nelisp-wasm-lisp--fixnum identity))
           ((= count 1)
            (pcase head
              ('- `(nlw-sub ,(nelisp-wasm-lisp--fixnum 0) ,(car values)))
              ('/ `(nlw-div ,(nelisp-wasm-lisp--fixnum 1) ,(car values)))
              ((or 'max 'min) `(,function ,(car values) ,(car values)))
              (_ `(,function ,(nelisp-wasm-lisp--fixnum identity) ,(car values)))))
           ((= count 2) `(,function ,@values))
           (t
            ;; GNU evaluates every argument before the first operation.
            (nelisp-wasm-lisp--bind
             values env
             (lambda (names)
               (let ((form (car names)))
                 (dolist (name (cdr names) form)
                   (setq form `(,function ,form ,name))))))))))
       ((assq head nelisp-wasm-lisp--comparisons)
        (let ((function (cdr (assq head nelisp-wasm-lisp--comparisons))))
          (arity (>= count 1))
          (pcase count
            (1 `(seq (nlw-num ,(car values)) ,nelisp-wasm-lisp--t))
            (2 `(,function ,@values))
            (_ (nelisp-wasm-lisp--unsupported :variadic-comparison head)))))
       ((eq head '/=)
        (arity (= count 2))
        `(nlw-bool (= (nlw-eqn ,@values) ,nelisp-wasm-lisp--nil)))
       ((eq head '1+)
        (arity (= count 1))
        `(nlw-add ,(car values) ,(nelisp-wasm-lisp--fixnum 1)))
       ((eq head '1-)
        (arity (= count 1))
        `(nlw-sub ,(car values) ,(nelisp-wasm-lisp--fixnum 1)))
       ((eq head 'list)
        (nelisp-wasm-lisp--list values))
       ((eq head 'vector)
        (nelisp-wasm-lisp--bind
         values env
         (lambda (names)
           (let ((v (nelisp-wasm-lisp--fresh "v")))
             `(let ((,v (nlw-make-vector-n ,count)))
                (seq ,@(cl-loop for name in names for i from 0
                                collect `(ptr-write-u64 ,v ,(+ 16 (* 8 i)) ,name))
                     ,v))))))
       ((eq head 'make-vector)
        (arity (= count 2))
        `(nlw-make-vector ,@values))
       ((eq head 'append)
        (cond ((= count 0) nelisp-wasm-lisp--nil)
              (t (nelisp-wasm-lisp--bind
                  values env
                  (lambda (names)
                    (let ((form (car (last names))))
                      (dolist (name (cdr (reverse names)) form)
                        (setq form `(nlw-append ,name ,form)))))))))
       ((fboundp head)
        (nelisp-wasm-lisp--unsupported :function head))
       ;; GNU signals before evaluating the arguments of an unknown function.
       (t `(nlw-error1 ,(nelisp-wasm-lisp--symbol 'void-function)
                       ,(nelisp-wasm-lisp--symbol head)))))))

(defun nelisp-wasm-lisp--expr (form env)
  "Compile the macro-expanded FORM in ENV to a DSL form."
  (cond
   ((symbolp form) (nelisp-wasm-lisp--variable form env))
   ((or (integerp form) (stringp form) (vectorp form))
    (nelisp-wasm-lisp--constant form))
   ((not (and (consp form) (symbolp (car form))))
    (nelisp-wasm-lisp--unsupported :form form))
   (t
    (let ((head (car form))
          (args (cdr form)))
      (pcase head
        ('quote (nelisp-wasm-lisp--constant (car args)))
        ('progn (nelisp-wasm-lisp--body args env))
        ('setq
         (let (forms)
           (while args
             (push (nelisp-wasm-lisp--set
                    (car args) (nelisp-wasm-lisp--expr (cadr args) env) env)
                   forms)
             (setq args (cddr args)))
           (cond ((null forms) nelisp-wasm-lisp--nil)
                 ((null (cdr forms)) (car forms))
                 (t `(seq ,@(nreverse forms))))))
        ('let (nelisp-wasm-lisp--let (car args) (cdr args) env nil))
        ('let* (nelisp-wasm-lisp--let (car args) (cdr args) env t))
        ('cond (nelisp-wasm-lisp--cond args env))
        ('and (nelisp-wasm-lisp--and args env))
        ('or (nelisp-wasm-lisp--or args env))
        ('prog1
         (let ((value (nelisp-wasm-lisp--fresh "r")))
           `(let ((,value ,(nelisp-wasm-lisp--expr (car args) env)))
              (seq ,(nelisp-wasm-lisp--body (cdr args) env) ,value))))
        ('while
         `(seq (while ,(nelisp-wasm-lisp--truth (car args) env)
                 ,(nelisp-wasm-lisp--body (cdr args) env))
               ,nelisp-wasm-lisp--nil))
        ('if `(if ,(nelisp-wasm-lisp--truth (car args) env)
                  ,(nelisp-wasm-lisp--expr (cadr args) env)
                ,(nelisp-wasm-lisp--body (cddr args) env)))
        (_ (nelisp-wasm-lisp--call head args env)))))))

(defun nelisp-wasm-lisp--defun (name arglist body)
  "Compile (defun NAME ARGLIST . BODY) to a DSL defun."
  (let* ((entry (assq name nelisp-wasm-lisp--functions))
         (env nil)
         (params (mapcar (lambda (arg)
                           (let ((param (nelisp-wasm-lisp--fresh "p")))
                             (push (cons arg param) env)
                             param))
                         arglist)))
    (when (stringp (car body))
      (setq body (if (cdr body) (cdr body) body)))
    (while (memq (car-safe (car body)) '(declare interactive))
      (setq body (cdr body)))
    `(defun ,(cadr entry) ,params
       ,(nelisp-wasm-lisp--body
         (mapcar #'macroexpand-all body) env))))

;;;###autoload
(defun nelisp-wasm-lisp-compile (forms file)
  "Compile FORMS, a program in the Lisp subset, to the wasm module FILE.
The program is `defun', `defvar', `defmacro', `require' and `nlw-test'
forms.  The
module exports `nlw-run', taking K and returning (OK . VALUE) for the
K-th `nlw-test' form, or (nil . CONDITION) when it signals.  Return the
number of test forms."
  (nelisp-wasm-lisp--reset)
  (setq nelisp-wasm-lisp--functions nil
        nelisp-wasm-lisp--specials nil
        nelisp-wasm-lisp--lambdas nil
        nelisp-wasm-lisp--counter 0)
  (let (tests defuns)
    (dolist (form forms)
      (pcase form
        (`(defmacro . ,_) (eval form t))
        (`(defun ,name ,arglist . ,body)
         (when (or (memq '&optional arglist) (memq '&rest arglist))
           (nelisp-wasm-lisp--unsupported :lambda-list arglist))
         (push (cons name (cons (nelisp-wasm-lisp--fresh "u") arglist))
               nelisp-wasm-lisp--functions)
         (push (list name arglist body) defuns))
        (`(nlw-test ,test) (push (cons nil test) tests))
        (`(require ,(and feature `(quote ,name))) (ignore feature) (require name))
        (`(,(or 'defvar 'defconst) ,name . ,value)
         (push name nelisp-wasm-lisp--specials)
         (when value
           ;; `defvar' leaves a bound variable alone.
           (push (cons t (if (eq (car form) 'defvar)
                             `(if (boundp ',name) nil (set ',name ,(car value)))
                           `(set ',name ,(car value))))
                 tests)))
        (_ (nelisp-wasm-lisp--unsupported :toplevel form))))
    (setq tests (nreverse tests))
    (let* ((user (mapcar (lambda (d) (apply #'nelisp-wasm-lisp--defun d))
                         (nreverse defuns)))
           (mains
            (cl-loop for test in tests for k from 0
                     collect `(defun ,(intern (format "nlw-form%d" k)) ()
                                ;; A head of 0 tells the host not to print.
                                (nlw-cons ,(if (car test) 0 nelisp-wasm-lisp--t)
                                          ,(nelisp-wasm-lisp--expr
                                            (macroexpand-all (cdr test)) nil)))))
           (dispatch `(nlw-decline 5)))
      (dotimes (k (length tests))
        (setq dispatch `(if (= p-k ,k) (,(intern (format "nlw-form%d" k)))
                          ,dispatch)))
      (let* ((runtime (append nelisp-wasm-lisp--runtime
                              (nelisp-wasm-lisp--data-runtime)))
             (run `(defun nlw-run (p-k) (catch 0 ,dispatch)))
             (blob (nelisp-wasm-lisp--blob)))
        (nelisp-aot-compile-to-object
         `(seq (data-blob nlw-static ,blob data)
               ,@runtime ,@user ,@(nreverse nelisp-wasm-lisp--lambdas)
               ,@mains ,run)
         file :arch 'wasm32 :format 'wasm)))
    (length tests)))

(defun nelisp-wasm-lisp-compile-file (source file)
  "Compile the program in the file SOURCE to the wasm module FILE."
  (let (forms)
    (with-temp-buffer
      (insert-file-contents source)
      (condition-case nil
          (while t (push (read (current-buffer)) forms))
        (end-of-file nil)))
    ;; The test files define `nlw-test' for the normal runtime.
    (setq forms (cl-remove-if (lambda (f) (and (eq (car-safe f) 'defmacro)
                                               (eq (nth 1 f) 'nlw-test)))
                              (nreverse forms)))
    (nelisp-wasm-lisp-compile forms file)))

(provide 'nelisp-wasm-lisp)

;;; nelisp-wasm-lisp.el ends here
