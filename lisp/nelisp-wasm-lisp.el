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
;; The program is read as lexically bound.
;;
;; Anything outside the subset is refused at compile time
;; (`nelisp-wasm-lisp-unsupported').  A case only visible at run time
;; (a regexp given to `split-string', for one) calls the host import
;; `nlw_decline', which
;; must not return.  Memory is collected by nelisp-wasm-lisp-gc.el.

;;; Code:

(require 'cl-lib)
(require 'nelisp-wasm-lisp-gc)
(require 'gv)
(require 'macroexp)
(defvar macroexp--dynvars)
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
(defconst nelisp-wasm-lisp--type-float 6 "[type, IEEE 754 bits].")
(defconst nelisp-wasm-lisp--type-record 7 "[type, n, slot...], slot 0 the type.")
(defconst nelisp-wasm-lisp--type-table 8 "[type, n, slot...], see the prelude.")
(defconst nelisp-wasm-lisp--type-bignum 9
  "[type, n, sign, n u32 limbs], least significant first.")
(defconst nelisp-wasm-lisp--scratch 4176
  "Cells the host writes formatted numbers into, one u32 a character.")
(defconst nelisp-wasm-lisp--scratch-chars 1200)

;;; Compiler state

(defvar nelisp-wasm-lisp--functions nil "Alist NAME -> (MANGLED . ARGLIST).")
(defvar nelisp-wasm-lisp--lambdas nil "Lifted DSL defuns.")
(defvar nelisp-wasm-lisp--counter 0)
(defvar nelisp-wasm-lisp--specials nil "Variables the program declared with `defvar'.")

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

(defun nelisp-wasm-lisp--float-bits (x)
  "The IEEE 754 bits of the float X."
  (cond
   ((or (isnan x) (= x (* 2 x) (1+ x)))
    (logior (if (< (copysign 1.0 x) 0) (ash 1 63) 0)
            (if (isnan x) #x7ff8000000000000 #x7ff0000000000000)))
   ((and (/= x 0) (< (abs x) 2.2250738585072014e-308))
    (logior (if (< x 0) (ash 1 63) 0) (truncate (ldexp (abs x) 1074))))
   (t (nelisp-aot-compiler--lisp-float-bits x))))

(defun nelisp-wasm-lisp--bignum (n)
  "Return the address of a static bignum object for the integer N."
  (let ((magnitude (abs n)) limbs words)
    (while (/= magnitude 0)
      (push (logand magnitude #xffffffff) limbs)
      (setq magnitude (ash magnitude -32)))
    (setq limbs (nreverse limbs))
    (let ((count (length limbs)))
      (while limbs
        (let ((low (pop limbs))
              (high (or (pop limbs) 0)))
          (push (logior low (ash high 32)) words)))
      (apply #'nelisp-wasm-lisp--words
             nelisp-wasm-lisp--type-bignum count (if (< n 0) 1 0)
             (nreverse words)))))

(defun nelisp-wasm-lisp--constant (value)
  "Return the tagged word for the constant VALUE."
  (cond
   ((integerp value)
    (if (and (<= (- (expt 2 61)) value) (< value (expt 2 61)))
        (nelisp-wasm-lisp--fixnum value)
      (nelisp-wasm-lisp--bignum value)))
   ((floatp value)
    (or (gethash value nelisp-wasm-lisp--objects)
        (puthash value (nelisp-wasm-lisp--words
                        nelisp-wasm-lisp--type-float
                        (nelisp-wasm-lisp--float-bits value))
                 nelisp-wasm-lisp--objects)))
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

(defvar nelisp-wasm-lisp--gc-cells nil
  "Address of the collector's static state.")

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
  (apply #'nelisp-wasm-lisp--words
         (make-list (/ nelisp-wasm-lisp--scratch-chars 2) 0))
  (setq nelisp-wasm-lisp--gc-cells
        (apply #'nelisp-wasm-lisp--words (make-list nelisp-wasm-lisp-gc-cells 0)))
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
  ;; The collector scans the static data up to here.
  (nelisp-wasm-lisp--patch
   (+ nelisp-wasm-lisp--gc-cells nelisp-wasm-lisp-gc-static-end)
   (+ nelisp-wasm-lisp--base nelisp-wasm-lisp--size))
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
    (defun nlw-decline-word (p-code)
      (extern-call nlw_decline (sar p-code 2)))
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

(defun nelisp-wasm-lisp--function-runtime ()
  "Runtime functions for closures and `funcall'."
  (let ((nil* nelisp-wasm-lisp--nil)
        (cons* nelisp-wasm-lisp--type-cons)
        (sym nelisp-wasm-lisp--type-symbol)
        (clo nelisp-wasm-lisp--type-closure))
    `((defun nlw-make-closure (p-code p-n)
        (let ((c (alloc-bytes (+ 24 (* 8 p-n)) 8)))
          (seq (ptr-write-u64 c 0 ,clo)
               (ptr-write-u64 c 8 p-code)
               (ptr-write-u64 c 16 p-n)
               c)))
      (defun nlw-invoke (p-c p-args)
        (call-ptr (ptr-read-u64 p-c 8) p-c p-args))
      (defun nlw-funcall (p-f p-args)
        (let ((type (nlw-type p-f)))
          (if (= type ,clo) (nlw-invoke p-f p-args)
            (if (= type ,sym)
                (let ((c (nlw-resolve p-f)))
                  (if (= c 0)
                      (if (= (ptr-read-u64 p-f 24) ,nelisp-wasm-lisp--t)
                          (nlw-decline 7)
                        (nlw-error1 ,(nelisp-wasm-lisp--symbol 'void-function) p-f))
                    (if (< c 3) (nlw-decline 7) (nlw-invoke c p-args))))
              ;; A list may be a lambda form, which only an evaluator runs.
              (if (= type ,cons*) (nlw-decline 6)
                (nlw-error1 ,(nelisp-wasm-lisp--symbol 'invalid-function) p-f))))))
      (defun nlw-functionp (p-f)
        (nlw-bool (if (= (nlw-type p-f) ,clo) 1
                    (if (= (nlw-type p-f) ,sym)
                        (let ((c (nlw-resolve p-f))) (if (= c 1) 1 (> c 2)))
                      0))))
      ;; The arguments of `apply', the last of which is a list.
      (defun nlw-spread (p-list)
        (let ((n (nlw-list-length p-list)))
          (seq n p-list)))
      (defun nlw-mapcar (p-f p-list)
        (let ((tail (nlw-seq-list p-list)) (acc ,nil*))
          (seq
           (while (= (nlw-type tail) ,cons*)
             (seq (setq acc (nlw-cons
                             (nlw-funcall p-f (nlw-cons (ptr-read-u64 tail 8) ,nil*))
                             acc))
                  (setq tail (ptr-read-u64 tail 16))))
           (nlw-nreverse acc))))
      (defun nlw-mapc (p-f p-list)
        (let ((tail (nlw-seq-list p-list)))
          (seq
           (while (= (nlw-type tail) ,cons*)
             (seq (nlw-funcall p-f (nlw-cons (ptr-read-u64 tail 8) ,nil*))
                  (setq tail (ptr-read-u64 tail 16))))
           p-list))))))

(defun nelisp-wasm-lisp--condition-runtime ()
  "Runtime functions for `signal', `throw' and `condition-case'."
  (let ((nil* nelisp-wasm-lisp--nil)
        (catches nelisp-wasm-lisp--catches))
    `((defun nlw-enter ()
        (let ((depth (+ (ptr-read-u64 ,(nelisp-wasm-lisp--depth-cell) 0) 1))
              (max (ptr-read-u64
                    ,(+ (nelisp-wasm-lisp--symbol 'max-lisp-eval-depth) 16) 0)))
          (seq
           (ptr-write-u64 ,(nelisp-wasm-lisp--depth-cell) 0 depth)
           ;; As GNU, the limit is never below 100.
           (if (if (> depth 100)
                   (if (= (logand max 3) 1) (> depth (sar max 2)) 0)
                 0)
               (nlw-signal ,(nelisp-wasm-lisp--symbol 'excessive-lisp-nesting)
                           (nlw-cons (+ (shl depth 2) 1) ,nil*))
             0))))
      (defun nlw-lisp-signal (p-symbol p-data)
        (let ((symbol p-symbol))
          (seq
           (if (= symbol ,nil*)
               (if (= (nlw-type p-data) ,nelisp-wasm-lisp--type-cons)
                   (nlw-decline 14)
                 (setq symbol ,(nelisp-wasm-lisp--symbol 'error)))
             0)
           (let ((names (ptr-read-u64 (nlw-need-symbol symbol) 24)))
             (seq
              ;; A run-time symbol's `error-conditions' are unknown here.
              (if (= names ,nelisp-wasm-lisp--t) (nlw-decline 14) 0)
              (if (= names ,nil*)
                  (nlw-error2 ,(nelisp-wasm-lisp--symbol 'error)
                              ,(nelisp-wasm-lisp--string "Invalid error symbol")
                              symbol)
                (nlw-signal symbol p-data)))))))
      (defun nlw-throw (p-tag p-value)
        ;; As in GNU, a nil tag never finds its catch.
        (if (if (= p-tag ,nil*) 1
              (= (nlw-memq p-tag (ptr-read-u64 ,catches 0)) ,nil*))
            (nlw-error2 ,(nelisp-wasm-lisp--symbol 'no-catch) p-tag p-value)
          (throw p-tag p-value)))
      ;; Non-nil when the condition name P-NAME handles the error P-CONDITION.
      (defun nlw-handles (p-name p-condition)
        (if (= p-name ,nelisp-wasm-lisp--t) 1
          (let ((names (ptr-read-u64 (nlw-car p-condition) 24)))
            (if (= names ,nelisp-wasm-lisp--t) 0
              (if (= (nlw-memq p-name names) ,nil*) 0 1))))))))

(defun nelisp-wasm-lisp--catch (tag body env)
  (let ((word (nelisp-wasm-lisp--fresh "t"))
        (saved (nelisp-wasm-lisp--fresh "s"))
        (result (nelisp-wasm-lisp--fresh "r"))
        (cell nelisp-wasm-lisp--catches))
    (nelisp-wasm-lisp--keep-depth
     `(let ((,word ,(nelisp-wasm-lisp--expr tag env)))
        (let ((,saved (ptr-read-u64 ,cell 0)))
          (seq (ptr-write-u64 ,cell 0 (nlw-cons ,word ,saved))
               (let ((,result (catch ,word ,(nelisp-wasm-lisp--body body env))))
                 (seq (ptr-write-u64 ,cell 0 ,saved) ,result))))))))

(defun nelisp-wasm-lisp--unwind-protect (body cleanups env)
  (let ((saved (nelisp-wasm-lisp--fresh "s"))
        (depth (nelisp-wasm-lisp--fresh "d"))
        (cell nelisp-wasm-lisp--catches))
    `(let ((,saved (ptr-read-u64 ,cell 0)))
       (let ((,depth (ptr-read-u64 ,(nelisp-wasm-lisp--depth-cell) 0)))
         (unwind-protect
             ,(nelisp-wasm-lisp--expr body env)
           (seq (ptr-write-u64 ,cell 0 ,saved)
                (ptr-write-u64 ,(nelisp-wasm-lisp--depth-cell) 0 ,depth)
                ,(nelisp-wasm-lisp--body cleanups env)))))))

(defun nelisp-wasm-lisp--condition-case (var body handlers env)
  (let* ((saved (nelisp-wasm-lisp--fresh "s"))
         (ok (nelisp-wasm-lisp--fresh "ok"))
         (result (nelisp-wasm-lisp--fresh "r"))
         (value (nelisp-wasm-lisp--fresh "v"))
         (condition (nelisp-wasm-lisp--fresh "e"))
         (cell nelisp-wasm-lisp--catches)
         (success (assq :success handlers))
         (dispatch `(throw 0 ,result)))
    (cl-flet ((handle (word forms)
                (if var
                    (nelisp-wasm-lisp--bind-params
                     (list var) (list word) forms env)
                  (nelisp-wasm-lisp--body forms env))))
      (dolist (handler (reverse (remq success handlers)))
        (let ((names (if (listp (car handler)) (car handler) (list (car handler))))
              (test 0))
          (dolist (name names)
            (setq test `(if (nlw-handles ,(nelisp-wasm-lisp--symbol name) ,condition)
                            1 ,test)))
          (setq dispatch `(if ,test ,(handle condition (cdr handler)) ,dispatch))))
      `(let ((,saved (ptr-read-u64 ,cell 0)))
         (let ((,ok 0))
           (let ((,result
                  ,(nelisp-wasm-lisp--keep-depth
                    `(catch 0 (let ((,value ,(nelisp-wasm-lisp--expr body env)))
                                (seq (setq ,ok 1) ,value))))))
             (if ,ok
                 ,(if success (handle result (cdr success)) result)
               (let ((,condition (nlw-cdr ,result)))
                 (seq (ptr-write-u64 ,cell 0 ,saved)
                      ,dispatch)))))))))

(defun nelisp-wasm-lisp--string-runtime ()
  "Runtime functions for strings, symbol names and printing.
A string under construction is a list of its character fixnums, newest
first; `nlw-finish' makes the string."
  (let ((nil* nelisp-wasm-lisp--nil)
        (cons* nelisp-wasm-lisp--type-cons)
        (vec nelisp-wasm-lisp--type-vector)
        (str nelisp-wasm-lisp--type-string)
        (sym nelisp-wasm-lisp--type-symbol)
        (big nelisp-wasm-lisp--type-bignum)
        (flt nelisp-wasm-lisp--type-float)
        (rec nelisp-wasm-lisp--type-record)
        (tab nelisp-wasm-lisp--type-table)
        (obarray* nelisp-wasm-lisp--obarray))
    (cl-flet ((emit (char acc) `(nlw-cons ,(nelisp-wasm-lisp--fixnum char) ,acc))
              (code (char) (nelisp-wasm-lisp--fixnum char)))
             `((defun nlw-make-string-n (p-n)
                 (let ((v (alloc-bytes (+ 16 (* 8 (/ (+ p-n 1) 2))) 8)))
                   (seq (ptr-write-u64 v 0 ,str) (ptr-write-u64 v 8 p-n) v)))
               (defun nlw-ref (p-s p-i) (ptr-read-u32 p-s (+ 16 (* 4 p-i))))
               (defun nlw-put (p-s p-i p-c) (ptr-write-u32 p-s (+ 16 (* 4 p-i)) p-c))
               (defun nlw-finish (p-acc)
                 (let ((n (nlw-list-length p-acc)) (tail p-acc))
                   (let ((v (nlw-make-string-n n)) (i (- n 1)))
                     (seq (while (>= i 0)
                            (seq (nlw-put v i (sar (ptr-read-u64 tail 8) 2))
                                 (setq tail (ptr-read-u64 tail 16))
                                 (setq i (- i 1))))
                          v))))
               (defun nlw-add-range (p-acc p-s p-from p-to)
                 (let ((acc p-acc) (i p-from))
                   (seq (while (< i p-to)
                          (seq (setq acc (nlw-cons (+ (shl (nlw-ref p-s i) 2) 1) acc))
                               (setq i (+ i 1))))
                        acc)))
               (defun nlw-add-string (p-acc p-s)
                 (nlw-add-range p-acc p-s 0 (ptr-read-u64 p-s 8)))
               (defun nlw-char (p-c)
                 (if (if (= (logand p-c 3) 1)
                         (if (< (sar p-c 2) 0) 0 (<= (sar p-c 2) 4194303))
                       0)
                     (if (<= (sar p-c 2) 1114111) p-c (nlw-decline 9))
                   ,(nelisp-wasm-lisp--wta 'characterp 'p-c)))
               ;; One argument of `concat'.
               (defun nlw-add-sequence (p-acc p-x)
                 (let ((type (nlw-type p-x)) (acc p-acc))
                   (if (= type ,str) (nlw-add-string acc p-x)
                     (if (= type ,vec)
                         (let ((n (ptr-read-u64 p-x 8)) (i 0))
                           (seq (while (< i n)
                                  (seq (setq acc (nlw-cons (nlw-char (ptr-read-u64 p-x (+ 16 (* 8 i))))
                                                           acc))
                                       (setq i (+ i 1))))
                                acc))
                       (if (if (= p-x ,nil*) 1 (= type ,cons*))
                           (let ((tail p-x))
                             (seq (while (= (nlw-type tail) ,cons*)
                                    (seq (setq acc (nlw-cons (nlw-char (ptr-read-u64 tail 8)) acc))
                                         (setq tail (ptr-read-u64 tail 16))))
                                  (if (= tail ,nil*) acc ,(nelisp-wasm-lisp--wta 'listp 'tail))))
                         ,(nelisp-wasm-lisp--wta 'sequencep 'p-x))))))
               (defun nlw-substring (p-s p-from p-to)
                 (let ((type (nlw-type p-s)))
                   (seq
                    (if (= type ,str) 0
                      (if (= type ,vec) (nlw-decline 4) ,(nelisp-wasm-lisp--wta 'arrayp 'p-s)))
                    (let ((n (ptr-read-u64 p-s 8)))
                      (let ((from (if (= p-from ,nil*) 0
                                    (nlw-int p-from ,(nelisp-wasm-lisp--symbol 'integerp))))
                            (to (if (= p-to ,nil*) n
                                  (nlw-int p-to ,(nelisp-wasm-lisp--symbol 'integerp)))))
                        (seq
                         (if (< from 0) (setq from (+ from n)) 0)
                         (if (< to 0) (setq to (+ to n)) 0)
                         (if (if (< from 0) 1 (if (> from to) 1 (> to n)))
                             (nlw-signal ,(nelisp-wasm-lisp--symbol 'args-out-of-range)
                                         (nlw-cons p-s (nlw-cons p-from (nlw-cons p-to ,nil*))))
                           0)
                         (nlw-finish (nlw-add-range ,nil* p-s from to))))))))
               (defun nlw-make-string (p-n p-c)
                 (let ((n (if (= (logand p-n 3) 1) (sar p-n 2) -1)))
                   (seq
                    (if (< n 0) ,(nelisp-wasm-lisp--wta 'wholenump 'p-n) 0)
                    (if (> n 16777216) (nlw-decline 3) 0)
                    (let ((c (sar (nlw-char p-c) 2)) (v (nlw-make-string-n n)) (i 0))
                      (seq (while (< i n) (seq (nlw-put v i c) (setq i (+ i 1)))) v)))))
               ;; The text of a string or symbol, for the comparisons.
               (defun nlw-text (p-x)
                 (let ((type (nlw-type p-x)))
                   (if (= type ,str) p-x
                     (if (= type ,sym) (ptr-read-u64 p-x 8)
                       ,(nelisp-wasm-lisp--wta 'stringp 'p-x)))))
               (defun nlw-string-equal (p-a p-b)
                 (let ((a (nlw-text p-a)))
                   (nlw-bool (nlw-string-equal-p a (nlw-text p-b)))))
               (defun nlw-string-less (p-a p-b)
                 (let ((a (nlw-text p-a)))
                   (let ((b (nlw-text p-b)))
                     (let ((n (ptr-read-u64 a 8)) (m (ptr-read-u64 b 8)) (i 0))
                       (seq
                        (while (if (< i n) (if (< i m) (= (nlw-ref a i) (nlw-ref b i)) 0) 0)
                          (setq i (+ i 1)))
                        (nlw-bool (if (< i n)
                                      (if (< i m) (< (nlw-ref a i) (nlw-ref b i)) 0)
                                    (< i m))))))))
               ;; Case conversion: ASCII only, the rest declines.
               (defun nlw-case-char (p-c p-up)
                 (if (>= p-c 128) (nlw-decline 10)
                   (if p-up
                       (if (if (>= p-c 97) (<= p-c 122) 0) (- p-c 32) p-c)
                     (if (if (>= p-c 65) (<= p-c 90) 0) (+ p-c 32) p-c))))
               (defun nlw-case (p-x p-up)
                 (if (= (logand p-x 3) 1)
                     (+ (shl (nlw-case-char (sar p-x 2) p-up) 2) 1)
                   (if (= (nlw-type p-x) ,str)
                       (let ((n (ptr-read-u64 p-x 8)) (i 0))
                         (let ((v (nlw-make-string-n n)))
                           (seq (while (< i n)
                                  (seq (nlw-put v i (nlw-case-char (nlw-ref p-x i) p-up))
                                       (setq i (+ i 1))))
                                v)))
                     ,(nelisp-wasm-lisp--wta 'char-or-string-p 'p-x))))
               (defun nlw-upcase (p-x) (nlw-case p-x 1))
               (defun nlw-downcase (p-x) (nlw-case p-x 0))
               ;; Symbols.
               (defun nlw-symbol-name (p-s) (ptr-read-u64 (nlw-need-symbol p-s) 8))
               (defun nlw-intern (p-s)
                 (let ((name (if (= (nlw-type p-s) ,str) p-s
                               ,(nelisp-wasm-lisp--wta 'stringp 'p-s)))
                       (tail (ptr-read-u64 ,obarray* 0))
                       (found 0))
                   (seq
                    (while (if (= tail ,nil*) 0 (= found 0))
                      (seq
                       (if (nlw-string-equal-p (ptr-read-u64 (ptr-read-u64 tail 8) 8) name)
                           (setq found (ptr-read-u64 tail 8))
                         0)
                       (setq tail (ptr-read-u64 tail 16))))
                    (if found found
                      ;; A head of t in the condition slot marks a run-time symbol.
                      (let ((s (alloc-bytes 32 8))
                            (copy (nlw-finish (nlw-add-string ,nil* name))))
                        (seq
                         (ptr-write-u64 s 0 ,sym)
                         (ptr-write-u64 s 8 copy)
                         (ptr-write-u64 s 16 (if (= (nlw-ref copy 0) ,?:)
                                                 (if (= (ptr-read-u64 copy 8) 0) 0 s)
                                               0))
                         (ptr-write-u64 s 24 ,nelisp-wasm-lisp--t)
                         (ptr-write-u64 ,obarray* 0 (nlw-cons s (ptr-read-u64 ,obarray* 0)))
                         s))))))
               ;; Printing.
               (defun nlw-add-digits (p-acc p-n)
                 (let ((acc (if (>= p-n 10) (nlw-add-digits p-acc (/ p-n 10)) p-acc)))
                   (nlw-cons (+ (shl (+ ,?0 (- p-n (* 10 (/ p-n 10)))) 2) 1) acc)))
               (defun nlw-add-integer (p-acc p-n)
                 (if (< p-n 0)
                     (nlw-add-digits ,(emit ?- 'p-acc) (- 0 p-n))
                   (nlw-add-digits p-acc p-n)))
               (defun nlw-number-to-string (p-x)
                 (if (= (logand p-x 3) 1)
                     (nlw-finish (nlw-add-integer ,nil* (sar p-x 2)))
                   (if (= (nlw-type p-x) ,flt)
                       (nlw-format-float-bits (ptr-read-u64 p-x 8) 0 0 0)
                     (if (= (nlw-type p-x) ,big) (nlw-big-text p-x)
                       ,(nelisp-wasm-lisp--wta 'numberp 'p-x)))))
               (defun nlw-big-text (p-x)
                 (let ((s (nlw-make-string-n (extern-call nlw_big_text p-x))))
                   (extern-call nlw_big_text_store s)))
               (defun nlw-digit-p (p-c) (if (>= p-c ,?0) (<= p-c ,?9) 0))
               ;; A symbol whose printed form needs quoting declines.
               (defun nlw-plain-name (p-name)
                 (let ((n (ptr-read-u64 p-name 8)) (i 0) (other 0))
                   (seq
                    (if (= n 0) (nlw-decline 12) 0)
                    (while (< i n)
                      (let ((c (nlw-ref p-name i)))
                        (seq
                         (if (if (<= c 32) 1
                               (if (= c ,?\() 1 (if (= c ,?\)) 1 (if (= c ,?\[) 1 (if (= c ,?\]) 1
                                                                                    (if (= c ,?\") 1 (if (= c ,?') 1 (if (= c ,?`) 1 (if (= c ,?,) 1
                                                                                                                                       (if (= c ,?\;) 1 (if (= c ,?#) 1 (= c ,?\\))))))))))))
                             (nlw-decline 12) 0)
                         (if (if (nlw-digit-p c) 1
                               (if (= c ,?+) 1 (if (= c ,?-) 1 (if (= c ,?.) 1 (= c ,?e)))))
                             0
                           (setq other 1))
                         (setq i (+ i 1)))))
                    (if other 0
                      (if (if (= n 1) (if (= (nlw-ref p-name 0) ,?.) 0 1) 0) 0 (nlw-decline 12)))
                    (if (= (nlw-ref p-name 0) ,??) (nlw-decline 12) 0))))
               (defun nlw-print-string (p-acc p-s)
                 (let ((n (ptr-read-u64 p-s 8)) (i 0) (acc ,(emit ?\" 'p-acc)))
                   (seq
                    (while (< i n)
                      (let ((c (nlw-ref p-s i)))
                        (seq (if (if (= c ,?\") 1 (= c ,?\\))
                                 (setq acc ,(emit ?\\ 'acc))
                               0)
                             (setq acc (nlw-cons (+ (shl c 2) 1) acc))
                             (setq i (+ i 1)))))
                    ,(emit ?\" 'acc))))
               ;; The prefix GNU prints for (quote X) and (function X), or 0.
               (defun nlw-prefix (p-x)
                 (let ((head (ptr-read-u64 p-x 8)) (rest (ptr-read-u64 p-x 16)))
                   (if (= (nlw-type rest) ,cons*)
                       (if (= (ptr-read-u64 rest 16) ,nil*)
                           (if (= head ,(nelisp-wasm-lisp--symbol 'quote)) 1
                             (if (= head ,(nelisp-wasm-lisp--symbol 'function)) 2
                               (if (= head ,(nelisp-wasm-lisp--symbol '\`)) (nlw-decline 12) 0)))
                         0)
                     0)))
               (defun nlw-print (p-acc p-x p-escape)
                 (let ((type (nlw-type p-x)))
                   (if (= type 0) (nlw-add-integer p-acc (sar p-x 2))
                     (if (if (= type ,flt) 1 (= type ,big))
                         (nlw-add-string p-acc (nlw-number-to-string p-x))
                       (if (= type ,str)
                           (if p-escape (nlw-print-string p-acc p-x) (nlw-add-string p-acc p-x))
                         (if (= type ,sym)
                             (let ((name (ptr-read-u64 p-x 8)))
                               (seq (if p-escape (nlw-plain-name name) 0)
                                    (nlw-add-string p-acc name)))
                           (if (= type ,cons*)
                               (let ((prefix (nlw-prefix p-x)))
                                 (if prefix
                                     (nlw-print
                                      (if (= prefix 1) ,(emit ?' 'p-acc)
                                        ,(emit ?' (emit ?# 'p-acc)))
                                      (ptr-read-u64 (ptr-read-u64 p-x 16) 8) p-escape)
                                   (let ((acc (nlw-print ,(emit ?\( 'p-acc)
                                                         (ptr-read-u64 p-x 8) p-escape))
                                         (tail (ptr-read-u64 p-x 16)))
                                     (seq
                                      (while (= (nlw-type tail) ,cons*)
                                        (seq (setq acc (nlw-print ,(emit ?\s 'acc)
                                                                  (ptr-read-u64 tail 8) p-escape))
                                             (setq tail (ptr-read-u64 tail 16))))
                                      (if (= tail ,nil*) 0
                                        (setq acc (nlw-print ,(emit ?\s (emit ?. (emit ?\s 'acc)))
                                                             tail p-escape)))
                                      ,(emit ?\) 'acc)))))
                             (if (= type ,vec)
                                 (let ((n (ptr-read-u64 p-x 8)) (i 0) (acc ,(emit ?\[ 'p-acc)))
                                   (seq
                                    (while (< i n)
                                      (seq (if i (setq acc ,(emit ?\s 'acc)) 0)
                                           (setq acc (nlw-print acc (ptr-read-u64 p-x (+ 16 (* 8 i)))
                                                                p-escape))
                                           (setq i (+ i 1))))
                                    ,(emit ?\] 'acc)))
                               (if (= type ,rec)
                                   (let ((n (ptr-read-u64 p-x 8)) (i 0)
                                         (acc (nlw-add-string p-acc ,(nelisp-wasm-lisp--string "#s("))))
                                     (seq
                                      (while (< i n)
                                        (seq (if i (setq acc ,(emit ?\s 'acc)) 0)
                                             (setq acc (nlw-print acc (ptr-read-u64 p-x (+ 16 (* 8 i)))
                                                                  p-escape))
                                             (setq i (+ i 1))))
                                      ,(emit ?\) 'acc)))
                                 (if (= type ,tab) (nlw-print-table p-acc p-x p-escape)
                                   ;; A closure prints as GNU's byte code would not.
                                   (nlw-decline 12)))))))))))
               (defun nlw-print-table (p-acc p-x p-escape)
                 (let ((test (ptr-read-u64 p-x 16))
                       (weakness (ptr-read-u64 p-x 24))
                       (keys (ptr-read-u64 p-x 32))
                       (values (ptr-read-u64 p-x 40))
                       (used (sar (ptr-read-u64 p-x 72) 2))
                       (unused (ptr-read-u64 p-x 88))
                       (i 0) (first 1)
                       (acc (nlw-add-string p-acc ,(nelisp-wasm-lisp--string "#s(hash-table"))))
                   (seq
                    (if (= test ,(nelisp-wasm-lisp--symbol 'eql)) 0
                      (setq acc (nlw-print (nlw-add-string acc ,(nelisp-wasm-lisp--string " test "))
                                           test p-escape)))
                    (if (= weakness ,nil*) 0
                      (setq acc (nlw-print (nlw-add-string acc ,(nelisp-wasm-lisp--string " weakness "))
                                           weakness p-escape)))
                    (while (< i used)
                      (let ((key (ptr-read-u64 keys (+ 16 (* 8 i)))))
                        (seq
                         (if (= key unused) 0
                           (seq
                            (setq acc (nlw-add-string
                                       acc (if first ,(nelisp-wasm-lisp--string " data (")
                                             ,(nelisp-wasm-lisp--string " "))))
                            (setq first 0)
                            (setq acc (nlw-print acc key p-escape))
                            (setq acc (nlw-print ,(emit ?\s 'acc)
                                                 (ptr-read-u64 values (+ 16 (* 8 i))) p-escape))))
                         (setq i (+ i 1)))))
                    (if first 0 (setq acc ,(emit ?\) 'acc)))
                    ,(emit ?\) 'acc))))
               (defun nlw-prin1-to-string (p-x p-noescape)
                 (nlw-finish (nlw-print ,nil* p-x (= p-noescape ,nil*))))
               (defun nlw-concat-list (p-list)
                 (let ((tail p-list) (acc ,nil*))
                   (seq
                    (while (= (nlw-type tail) ,cons*)
                      (seq (setq acc (nlw-add-sequence acc (ptr-read-u64 tail 8)))
                           (setq tail (ptr-read-u64 tail 16))))
                    (nlw-finish acc))))
               (defun nlw-mapconcat (p-f p-list p-separator)
                 (let ((results (nlw-mapcar p-f p-list)) (acc ,nil*) (first 1))
                   (seq
                    (while (= (nlw-type results) ,cons*)
                      (seq
                       (if first (setq first 0)
                         (setq acc (nlw-add-sequence acc p-separator)))
                       (setq acc (nlw-add-sequence acc (ptr-read-u64 results 8)))
                       (setq results (ptr-read-u64 results 16))))
                    (nlw-finish acc))))))))

(defun nelisp-wasm-lisp--object-runtime ()
  "Runtime functions for records and hash tables."
  (let ((nil* nelisp-wasm-lisp--nil)
        (cons* nelisp-wasm-lisp--type-cons)
        (vec nelisp-wasm-lisp--type-vector)
        (str nelisp-wasm-lisp--type-string)
        (sym nelisp-wasm-lisp--type-symbol)
        (big nelisp-wasm-lisp--type-bignum)
        (flt nelisp-wasm-lisp--type-float)
        (rec nelisp-wasm-lisp--type-record)
        (tab nelisp-wasm-lisp--type-table))
    `((defun nlw-new-object (p-type p-n)
        (let ((n (sar p-n 2)) (i 0))
          (let ((v (alloc-bytes (+ 16 (* 8 n)) 8)))
            (seq (ptr-write-u64 v 0 (sar p-type 2))
                 (ptr-write-u64 v 8 n)
                 (while (< i n)
                   (seq (ptr-write-u64 v (+ 16 (* 8 i)) ,nil*) (setq i (+ i 1))))
                 v))))
      (defun nlw-slot (p-o p-i) (ptr-read-u64 p-o (+ 16 (* 8 (sar p-i 2)))))
      (defun nlw-set-slot (p-o p-i p-v)
        (seq (ptr-write-u64 p-o (+ 16 (* 8 (sar p-i 2))) p-v) p-v))
      (defun nlw-recordp (p-x) (nlw-bool (= (nlw-type p-x) ,rec)))
      (defun nlw-make-record (p-type p-n p-init)
        (let ((n (if (= (logand p-n 3) 1) (sar p-n 2) -1)))
          (seq
           (if (< n 0) ,(nelisp-wasm-lisp--wta 'wholenump 'p-n) 0)
           (if (>= n 4095) (nlw-decline 3) 0)
           (let ((v (nlw-new-object ,(+ (* 4 7) 1) (+ (shl (+ n 1) 2) 1)))
                 (i 0))
             (seq (ptr-write-u64 v 16 p-type)
                  (while (< i n)
                    (seq (ptr-write-u64 v (+ 24 (* 8 i)) p-init)
                         (setq i (+ i 1))))
                  v)))))
      (defun nlw-record-of-list (p-type p-list)
        (let ((n (nlw-list-length p-list)) (tail p-list) (i 0))
          (let ((v (nlw-new-object ,(+ (* 4 7) 1) (+ (shl (+ n 1) 2) 1))))
            (seq (ptr-write-u64 v 16 p-type)
                 (while (= (nlw-type tail) ,cons*)
                   (seq (ptr-write-u64 v (+ 24 (* 8 i)) (ptr-read-u64 tail 8))
                        (setq tail (ptr-read-u64 tail 16))
                        (setq i (+ i 1))))
                 v))))
      (defun nlw-table-p (p-x) (nlw-bool (= (nlw-type p-x) ,tab)))
      ;; A hash code under the test P-TEST (0 eq, 1 eql, 2 equal).
      (defun nlw-sxhash-raw (p-x p-test p-depth)
        (let ((type (nlw-type p-x)))
          (if (= p-test 0) p-x
            (if (= type ,flt) (ptr-read-u64 p-x 8)
             (if (= type ,big)
                 (let ((n (sar (+ (ptr-read-u64 p-x 8) 1) 1)) (i 0)
                       (h (ptr-read-u64 p-x 16)))
                   (seq (while (< i n)
                          (seq (setq h (+ (* 31 h) (ptr-read-u64 p-x (+ 24 (* 8 i)))))
                               (setq i (+ i 1))))
                        h))
              (if (= p-test 1) p-x
                (if (= type ,str)
                    (let ((n (ptr-read-u64 p-x 8)) (i 0) (h 2166136261))
                      (seq (while (< i n)
                             (seq (setq h (logand (* (logxor h (nlw-ref p-x i)) 16777619)
                                                  4294967295))
                                  (setq i (+ i 1))))
                           h))
                  (if (= type ,cons*)
                      (if (< p-depth 4)
                          (+ (* 31 (nlw-sxhash-raw (ptr-read-u64 p-x 8) 2 (+ p-depth 1)))
                             (nlw-sxhash-raw (ptr-read-u64 p-x 16) 2 (+ p-depth 1)))
                        7)
                    (if (if (= type ,vec) 1 (= type ,rec))
                        (let ((n (ptr-read-u64 p-x 8)) (i 0) (h type))
                          (seq (while (if (< i n) (< i (if (< p-depth 3) 8 0)) 0)
                                 (seq (setq h (+ (* 31 h)
                                                 (nlw-sxhash-raw
                                                  (ptr-read-u64 p-x (+ 16 (* 8 i)))
                                                  2 (+ p-depth 1))))
                                      (setq i (+ i 1))))
                               (+ h n)))
                      p-x)))))))))
      (defun nlw-sxhash (p-x p-test)
        (let ((h (nlw-sxhash-raw p-x (sar p-test 2) 0)))
          (+ (shl (logand (logxor h (shr h 29)) 1152921504606846975) 2) 1)))
      (defun nlw-type-of (p-x)
        (let ((type (nlw-type p-x)))
          (if (if (= type 0) 1 (= type ,big)) ,(nelisp-wasm-lisp--symbol 'integer)
            (if (= type ,flt) ,(nelisp-wasm-lisp--symbol 'float)
              (if (= type ,str) ,(nelisp-wasm-lisp--symbol 'string)
                (if (= type ,sym) ,(nelisp-wasm-lisp--symbol 'symbol)
                  (if (= type ,cons*) ,(nelisp-wasm-lisp--symbol 'cons)
                    (if (= type ,vec) ,(nelisp-wasm-lisp--symbol 'vector)
                      (if (= type ,rec) (ptr-read-u64 p-x 16)
                        (if (= type ,tab) ,(nelisp-wasm-lisp--symbol 'hash-table)
                          (nlw-decline 12))))))))))))))

(defun nelisp-wasm-lisp--host-runtime ()
  "Runtime functions writing through the host import `nlw_write'.
Stream 0 is standard output, 1 the echo area (standard error in batch)."
  `((defun nlw-write (p-string p-stream)
      (extern-call nlw_write p-string p-stream))
    (defun nlw-princ (p-x)
      (seq (nlw-write (nlw-prin1-to-string p-x ,nelisp-wasm-lisp--t) 0) p-x))
    (defun nlw-prin1 (p-x)
      (seq (nlw-write (nlw-prin1-to-string p-x ,nelisp-wasm-lisp--nil) 0) p-x))
    (defun nlw-terpri ()
      (seq (nlw-write ,(nelisp-wasm-lisp--string "\n") 0) ,nelisp-wasm-lisp--t))))

(defun nelisp-wasm-lisp--import (name arguments result)
  "DSL defun calling the host import NAME.
ARGUMENTS are (VAR TYPE) pairs, TYPE `integer' or `string'; RESULT is
`integer' or nil.  An integer is passed as its value, a string as the
address of its object."
  (let ((entry (assq name nelisp-wasm-lisp--functions))
        params words)
    (dolist (argument arguments)
      (let ((param (nelisp-wasm-lisp--fresh "p")))
        (push param params)
        (push (pcase (cadr argument)
                ('integer `(nlw-int ,param ,(nelisp-wasm-lisp--symbol 'integerp)))
                ('string `(if (= (nlw-type ,param) ,nelisp-wasm-lisp--type-string)
                              ,param
                            ,(nelisp-wasm-lisp--wta 'stringp param)))
                (type (nelisp-wasm-lisp--unsupported :import-type type)))
              words)))
    (let ((call `(extern-call ,name ,@(nreverse words))))
      `(defun ,(cadr entry) ,(nreverse params)
         ,(pcase result
            ('integer `(nlw-box ,call))
            ('nil `(seq ,call ,nelisp-wasm-lisp--nil))
            (type (nelisp-wasm-lisp--unsupported :import-type type)))))))

(defun nelisp-wasm-lisp--data-runtime ()
  "Runtime functions for conses, vectors, symbols and integers."
  (let ((nil* nelisp-wasm-lisp--nil)
        (cons* nelisp-wasm-lisp--type-cons)
        (vec nelisp-wasm-lisp--type-vector)
        (str nelisp-wasm-lisp--type-string)
        (big nelisp-wasm-lisp--type-bignum)
        (flt nelisp-wasm-lisp--type-float)
        (rec nelisp-wasm-lisp--type-record)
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
      ;; Numbers.  A fixnum has bit 0 set; a float is a heap object.
      (defun nlw-int (p-x p-predicate)
        (if (= (logand p-x 3) 1) (sar p-x 2)
          (nlw-error2 ,(nelisp-wasm-lisp--symbol 'wrong-type-argument)
                      p-predicate p-x)))
      (defun nlw-num (p-x)
        (nlw-int p-x ,(nelisp-wasm-lisp--symbol 'number-or-marker-p)))
      (defun nlw-imarker (p-x)
        (nlw-int p-x ,(nelisp-wasm-lisp--symbol 'integer-or-marker-p)))
      ;; An argument of a bit operation.
      (defun nlw-logint (p-x)
        (if (= (nlw-type p-x) ,flt) (nlw-imarker p-x) (nlw-num p-x)))
      ;; A host operation's result word: a fixnum, 0 for an overflow, or
      ;; the size of the bignum to allocate and have the host fill in.
      (defun nlw-big-result (p-r)
        (if (= (logand p-r 3) 1) p-r
          (if (= p-r 0)
              (nlw-signal ,(nelisp-wasm-lisp--symbol 'overflow-error) ,nil*)
            (extern-call nlw_big_store
                         (alloc-bytes (+ 24 (* 8 (sar (+ (sar p-r 2) 1) 1))) 8)))))
      (defun nlw-box (p-n)
        (if (= (sar (shl p-n 2) 2) p-n)
            (+ (shl p-n 2) 1)
          (nlw-big-result (extern-call nlw_big_from_i64 p-n))))
      (defun nlw-big-op (p-op p-a p-b)
        (nlw-big-result (extern-call nlw_big_op p-op p-a p-b)))
      (defun nlw-integer-raw (p-x)
        (if (= (logand p-x 3) 1) 1 (= (nlw-type p-x) ,big)))
      ;; Whether two numbers, not both fixnums, are both integers.
      (defun nlw-big-case (p-a p-b)
        (if (nlw-integer-raw p-a) (nlw-integer-raw p-b) 0))
      (defun nlw-make-float (p-bits)
        (let ((f (alloc-bytes 16 8)))
          (seq (ptr-write-u64 f 0 ,flt) (ptr-write-u64 f 8 p-bits) f)))
      (defun nlw-numberp-raw (p-x)
        (if (= (logand p-x 3) 1) 1
          (let ((type (nlw-type p-x)))
            (if (= type ,flt) 1 (= type ,big)))))
      ;; The double value of the number P-X, as bits.
      (defun nlw-double (p-x p-predicate)
        (if (= (logand p-x 3) 1) (f64-bits (i64-to-f64 (sar p-x 2)))
          (if (= (nlw-type p-x) ,flt) (ptr-read-u64 p-x 8)
            (if (= (nlw-type p-x) ,big) (extern-call nlw_big_double p-x)
              (nlw-error2 ,(nelisp-wasm-lisp--symbol 'wrong-type-argument)
                          p-predicate p-x)))))
      (defun nlw-arg-double (p-x)
        (nlw-double p-x ,(nelisp-wasm-lisp--symbol 'number-or-marker-p)))
      (defun nlw-either-float (p-a p-b)
        (if (= (nlw-type p-a) ,flt) 1 (= (nlw-type p-b) ,flt)))
      ;; The slow path of + - * /: a float result, or an error.
      (defun nlw-float-op (p-a p-b p-op)
        (let ((a (nlw-arg-double p-a)))
          (let ((b (nlw-arg-double p-b)))
            (nlw-make-float
             (if (= p-op 0) (f64-bits (f64-add (bits-to-f64 a) (bits-to-f64 b)))
               (if (= p-op 1) (f64-bits (f64-sub (bits-to-f64 a) (bits-to-f64 b)))
                 (if (= p-op 2) (f64-bits (f64-mul (bits-to-f64 a) (bits-to-f64 b)))
                   (f64-bits (f64-div (bits-to-f64 a) (bits-to-f64 b))))))))))
      (defun nlw-add (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1)
            (nlw-box (+ (sar p-a 2) (sar p-b 2)))
          (if (nlw-big-case p-a p-b) (nlw-big-op 0 p-a p-b)
            (nlw-float-op p-a p-b 0))))
      (defun nlw-sub (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1)
            (nlw-box (- (sar p-a 2) (sar p-b 2)))
          (if (nlw-big-case p-a p-b) (nlw-big-op 1 p-a p-b)
            (nlw-float-op p-a p-b 1))))
      (defun nlw-mul (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1)
            (let ((a (sar p-a 2)) (b (sar p-b 2)))
              (let ((r (* a b)))
                (if (if (= a 0) 1 (= (/ r a) b))
                    (nlw-box r)
                  (nlw-big-op 2 p-a p-b))))
          (if (nlw-big-case p-a p-b) (nlw-big-op 2 p-a p-b)
            (nlw-float-op p-a p-b 2))))
      (defun nlw-neg (p-a)
        (if (= (nlw-type p-a) ,flt)
            (nlw-make-float (logxor (ptr-read-u64 p-a 8) ,(- (expt 2 63))))
          (nlw-sub ,(nelisp-wasm-lisp--fixnum 0) p-a)))
      (defun nlw-nonzero (p-n)
        (if (= p-n 0)
            (nlw-signal ,(nelisp-wasm-lisp--symbol 'arith-error) ,nil*)
          p-n))
      (defun nlw-nonzero-word (p-x)
        (if (= p-x ,(nelisp-wasm-lisp--fixnum 0))
            (nlw-signal ,(nelisp-wasm-lisp--symbol 'arith-error) ,nil*)
          p-x))
      (defun nlw-div (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1)
            (nlw-box (/ (sar p-a 2) (nlw-nonzero (sar p-b 2))))
          (if (nlw-big-case p-a p-b)
              (seq (nlw-nonzero-word p-b) (nlw-big-op 3 p-a p-b))
            (nlw-float-op p-a p-b 3))))
      ;; `/' converts its first argument when any argument is a float.
      (defun nlw-contagion (p-a p-rest)
        (let ((tail p-rest) (found 0))
          (seq (while (= (nlw-type tail) ,cons*)
                 (seq (if (= (nlw-type (ptr-read-u64 tail 8)) ,flt) (setq found 1) 0)
                      (setq tail (ptr-read-u64 tail 16))))
               (if (if found (= (logand p-a 3) 1) 0)
                   (nlw-make-float (nlw-arg-double p-a))
                 p-a))))
      (defun nlw-check-imarker (p-x)
        (if (nlw-integer-raw p-x) p-x
          (nlw-error2 ,(nelisp-wasm-lisp--symbol 'wrong-type-argument)
                      ,(nelisp-wasm-lisp--symbol 'integer-or-marker-p) p-x)))
      (defun nlw-rem (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1)
            (let ((a (sar p-a 2)) (b (nlw-nonzero (sar p-b 2))))
              (nlw-box (- a (* (/ a b) b))))
          (seq (nlw-check-imarker p-a)
               (nlw-check-imarker p-b)
               (nlw-big-op 4 p-a (nlw-nonzero-word p-b)))))
      (defun nlw-mod (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1)
            (nlw-box (mod (sar p-a 2) (nlw-nonzero (sar p-b 2))))
          (if (nlw-big-case p-a p-b)
              (nlw-big-op 5 p-a (nlw-nonzero-word p-b))
            (let ((a (nlw-arg-double p-a)))
              (let ((b (nlw-arg-double p-b)))
                (nlw-make-float (extern-call nlw_fmod a b)))))))
      ;; -1, 0 or 1 comparing the double bits P-A and P-B; 2 when unordered.
      (defun nlw-compare-doubles (p-a p-b)
        (if (f64-lt (bits-to-f64 p-a) (bits-to-f64 p-b)) -1
          (if (f64-gt (bits-to-f64 p-a) (bits-to-f64 p-b)) 1
            (if (if (f64-le (bits-to-f64 p-a) (bits-to-f64 p-b))
                    (f64-ge (bits-to-f64 p-a) (bits-to-f64 p-b))
                  0)
                0 2))))
      ;; The integer P-I against the double P-F, exactly.
      (defun nlw-compare-mixed (p-i p-f)
        (let ((r (nlw-compare-doubles (f64-bits (i64-to-f64 p-i)) p-f)))
          (if (= r 0)
              (let ((j (f64-to-i64-trunc (bits-to-f64 p-f))))
                (if (< p-i j) -1 (if (> p-i j) 1 0)))
            r)))
      (defun nlw-compare (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1)
            ;; Tagging keeps the order.
            (if (< p-a p-b) -1 (if (> p-a p-b) 1 0))
          (seq
           (if (nlw-numberp-raw p-a) 0 (nlw-arg-double p-a))
           (if (nlw-numberp-raw p-b) 0 (nlw-arg-double p-b))
           (if (if (= (nlw-type p-a) ,big) 1 (= (nlw-type p-b) ,big))
               (extern-call nlw_big_compare p-a p-b)
             (if (= (logand p-a 3) 1)
                 (nlw-compare-mixed (sar p-a 2) (ptr-read-u64 p-b 8))
               (if (= (logand p-b 3) 1)
                   (let ((r (nlw-compare-mixed (sar p-b 2) (ptr-read-u64 p-a 8))))
                     (if (= r 2) 2 (- 0 r)))
                 (nlw-compare-doubles (ptr-read-u64 p-a 8) (ptr-read-u64 p-b 8))))))))
      (defun nlw-eqn (p-a p-b) (nlw-bool (= (nlw-compare p-a p-b) 0)))
      (defun nlw-lt (p-a p-b) (nlw-bool (= (nlw-compare p-a p-b) -1)))
      (defun nlw-gt (p-a p-b) (nlw-bool (= (nlw-compare p-a p-b) 1)))
      (defun nlw-le (p-a p-b)
        (let ((r (nlw-compare p-a p-b))) (nlw-bool (if (= r -1) 1 (= r 0)))))
      (defun nlw-ge (p-a p-b)
        (let ((r (nlw-compare p-a p-b))) (nlw-bool (if (= r 1) 1 (= r 0)))))
      ;; GNU keeps the earlier value unless the later one is better or a NaN.
      (defun nlw-max (p-a p-b)
        (let ((r (nlw-compare p-b p-a)))
          (if (= r 1) p-b
            (if (= r 2) (if (nlw-isnan-raw p-b) p-b p-a) p-a))))
      (defun nlw-min (p-a p-b)
        (let ((r (nlw-compare p-b p-a)))
          (if (= r -1) p-b
            (if (= r 2) (if (nlw-isnan-raw p-b) p-b p-a) p-a))))
      (defun nlw-isnan-raw (p-x)
        (if (= (nlw-type p-x) ,flt)
            (= (nlw-compare-doubles (ptr-read-u64 p-x 8) (ptr-read-u64 p-x 8)) 2)
          0))
      (defun nlw-check-logint (p-x)
        (if (= (nlw-type p-x) ,big) p-x (seq (nlw-logint p-x) p-x)))
      (defun nlw-logand (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1) (logand p-a p-b)
          (seq (nlw-check-logint p-a) (nlw-check-logint p-b)
               (nlw-big-op 6 p-a p-b))))
      (defun nlw-logior (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1) (logior p-a p-b)
          (seq (nlw-check-logint p-a) (nlw-check-logint p-b)
               (nlw-big-op 7 p-a p-b))))
      (defun nlw-logxor (p-a p-b)
        (if (= (logand (logand p-a p-b) 3) 1) (+ (logxor p-a p-b) 1)
          (seq (nlw-check-logint p-a) (nlw-check-logint p-b)
               (nlw-big-op 8 p-a p-b))))
      (defun nlw-check-integer (p-x)
        (if (nlw-integer-raw p-x) p-x
          (nlw-error2 ,(nelisp-wasm-lisp--symbol 'wrong-type-argument)
                      ,(nelisp-wasm-lisp--symbol 'integerp) p-x)))
      (defun nlw-ash (p-a p-b)
        (seq (nlw-check-integer p-a)
             (nlw-check-integer p-b)
             (nlw-big-op 9 p-a p-b)))
      (defun nlw-integerp (p-x) (nlw-bool (nlw-integer-raw p-x)))
      (defun nlw-fixnump (p-x) (nlw-bool (= (logand p-x 3) 1)))
      (defun nlw-bignump (p-x) (nlw-bool (= (nlw-type p-x) ,big)))
      (defun nlw-numberp (p-x) (nlw-bool (nlw-numberp-raw p-x)))
      (defun nlw-floatp (p-x) (nlw-bool (= (nlw-type p-x) ,flt)))
      (defun nlw-natnump (p-x)
        (if (= (logand p-x 3) 1) (nlw-bool (>= (sar p-x 2) 0))
          (if (= (nlw-type p-x) ,big) (nlw-bool (= (ptr-read-u64 p-x 16) 0)) ,nil*)))
      (defun nlw-float-abs (p-x)
        (nlw-make-float (logand (ptr-read-u64 p-x 8) ,(1- (expt 2 63)))))
      (defun nlw-float-sqrt (p-x)
        (nlw-make-float (f64-bits (f64-call sqrt (bits-to-f64 (ptr-read-u64 p-x 8))))))
      ;; The host writes a number's text into the scratch cells.
      (defun nlw-format-float-bits (p-value p-conv p-precision p-flags)
        (let ((n (extern-call nlw_format_float p-value p-conv p-precision p-flags
                              ,nelisp-wasm-lisp--scratch))
              (i 0))
          (seq
           (if (< n 0) (nlw-decline 16) 0)
           (let ((s (nlw-make-string-n n)))
             (seq (while (< i n)
                    (seq (nlw-put s i (ptr-read-u32 ,nelisp-wasm-lisp--scratch (* 4 i)))
                         (setq i (+ i 1))))
                  s)))))
      ;; The primitive of `format': X under %e, %f or %g.
      (defun nlw-format-float (p-x p-conv p-precision p-flags)
        (let ((precision (nlw-int p-precision ,(nelisp-wasm-lisp--symbol 'integerp))))
          (seq
           (if (> precision 700) (nlw-decline 16) 0)
           (if (= (logand p-x 3) 1)
               (nlw-format-float-bits (sar p-x 2) (sar p-conv 2) precision
                                      (logior (sar p-flags 2) 8))
             (nlw-format-float-bits (nlw-arg-double p-x) (sar p-conv 2) precision
                                    (sar p-flags 2))))))
      (defun nlw-float-trunc (p-x)
        (nlw-make-float
         (f64-bits (f64-call trunc (bits-to-f64 (nlw-double p-x ,(nelisp-wasm-lisp--symbol 'numberp)))))))
      (defun nlw-float-quotient (p-n p-d p-mode)
        (nlw-big-result
         (extern-call nlw_float_quotient p-n p-d (sar p-mode 2))))
      (defun nlw-parse-float (p-s p-from p-to)
        (nlw-make-float
         (extern-call nlw_parse_float p-s (sar p-from 2) (sar p-to 2))))
      (defun nlw-eql-p (p-a p-b)
        (if (= p-a p-b) 1
          (if (= (nlw-type p-a) ,flt)
              (if (= (nlw-type p-b) ,flt)
                  (= (ptr-read-u64 p-a 8) (ptr-read-u64 p-b 8))
                0)
            (if (= (nlw-type p-a) ,big)
                (if (= (nlw-type p-b) ,big)
                    (= (extern-call nlw_big_compare p-a p-b) 0)
                  0)
              0))))
      (defun nlw-eql (p-a p-b) (nlw-bool (nlw-eql-p p-a p-b)))
      (defun nlw-memql (p-x p-list)
        (let ((tail p-list))
          (seq
           (while (if (= (nlw-type tail) ,cons*)
                      (if (nlw-eql-p (ptr-read-u64 tail 8) p-x) 0 1)
                    0)
             (setq tail (ptr-read-u64 tail 16)))
           (if (= (nlw-type tail) ,cons*) tail
             (if (= tail ,nil*) ,nil* ,(nelisp-wasm-lisp--wta 'listp 'p-list))))))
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
        ;; Down the cdrs in a loop, so that a long list stays shallow.
        (let ((same 1))
          (seq
           (while (if (= p-a p-b) 0
                    (if (= (nlw-type p-a) ,cons*)
                        (if (= (nlw-type p-b) ,cons*)
                            (if same
                                (setq same (nlw-equal-p (ptr-read-u64 p-a 8)
                                                        (ptr-read-u64 p-b 8)))
                              0)
                          0)
                      0))
             (seq (setq p-a (ptr-read-u64 p-a 16))
                  (setq p-b (ptr-read-u64 p-b 16))))
           (if same (nlw-equal-atoms p-a p-b) 0))))
      (defun nlw-equal-atoms (p-a p-b)
        (if (= p-a p-b) 1
          (let ((type (nlw-type p-a)))
            (if (= type (nlw-type p-b))
                (if (= type ,cons*) 0
                  (if (= type ,str) (nlw-string-equal-p p-a p-b)
                    (if (if (= type ,vec) 1 (= type ,rec))
                        (if (= (ptr-read-u64 p-a 8) (ptr-read-u64 p-b 8))
                            (nlw-equal-words p-a p-b (ptr-read-u64 p-a 8) 16)
                          0)
                      (if (if (= type ,flt) 1 (= type ,big)) (nlw-eql-p p-a p-b) 0))))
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
          (if (if (= type ,vec) 1 (= type ,rec))
              (let ((i (nlw-vector-index p-v p-i)))
                (ptr-read-u64 p-v (+ 16 (* 8 i))))
            (if (= type ,str)
                (let ((i (nlw-vector-index p-v p-i)))
                  (+ (shl (ptr-read-u32 p-v (+ 16 (* 4 i))) 2) 1))
              ,(nelisp-wasm-lisp--wta 'arrayp 'p-v)))))
      (defun nlw-aset (p-v p-i p-x)
        (let ((type (nlw-type p-v)))
          (if (if (= type ,vec) 1 (= type ,rec))
              (let ((i (nlw-vector-index p-v p-i)))
                (seq (ptr-write-u64 p-v (+ 16 (* 8 i)) p-x) p-x))
            (if (= type ,str) (nlw-decline 4)
              ,(nelisp-wasm-lisp--wta 'arrayp 'p-v)))))
      (defun nlw-vector-of-list (p-list)
        (let ((v (nlw-make-vector-n (nlw-list-length p-list))) (tail p-list) (i 0))
          (seq (while (= (nlw-type tail) ,cons*)
                 (seq (ptr-write-u64 v (+ 16 (* 8 i)) (ptr-read-u64 tail 8))
                      (setq tail (ptr-read-u64 tail 16))
                      (setq i (+ i 1))))
               v)))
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
              (if (if (= type ,vec) 1 (if (= type ,str) 1 (= type ,rec)))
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
          (if (= (nlw-type p-x) ,str)
              (let ((n (ptr-read-u64 p-x 8)) (i 0))
                (let ((v (nlw-make-string-n n)))
                  (seq (while (< i n)
                         (seq (nlw-put v i (nlw-ref p-x (- (- n 1) i)))
                              (setq i (+ i 1))))
                       v)))
            (if (if (= p-x ,nil*) 1 (= (nlw-type p-x) ,cons*))
                (nlw-reverse-onto p-x ,nil*)
              ,(nelisp-wasm-lisp--wta 'sequencep 'p-x)))))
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
             ;; GNU's data for a dotted list is its half-reversed state.
             (if (= tail ,nil*) acc (nlw-decline 4))))))
      ;; P-X as a list, for the sequence functions.
      (defun nlw-seq-list (p-x)
        (if (= p-x ,nil*) ,nil*
          (let ((type (nlw-type p-x)))
            (if (= type ,cons*)
                ;; A dotted list is no sequence; say so before any element.
                (let ((tail p-x))
                  (seq (while (= (nlw-type tail) ,cons*)
                         (setq tail (ptr-read-u64 tail 16)))
                       (if (= tail ,nil*) p-x ,(nelisp-wasm-lisp--wta 'listp 'tail))))
              (if (if (= type ,vec) 1 (= type ,str))
                  (let ((i (- (ptr-read-u64 p-x 8) 1)) (acc ,nil*))
                    (seq (while (>= i 0)
                           (seq (setq acc (nlw-cons
                                           (if (= type ,vec)
                                               (ptr-read-u64 p-x (+ 16 (* 8 i)))
                                             (+ (shl (ptr-read-u32 p-x (+ 16 (* 4 i))) 2) 1))
                                           acc))
                                (setq i (- i 1))))
                         acc))
                ,(nelisp-wasm-lisp--wta 'sequencep 'p-x))))))
      ;; Two-argument `append': copy the first list onto the second.
      (defun nlw-append-list (p-a p-b)
        (if (= p-a ,nil*) p-b
          (if (= (nlw-type p-a) ,cons*)
              (let ((head (nlw-cons (ptr-read-u64 p-a 8) p-b)))
                (let ((end head) (tail (ptr-read-u64 p-a 16)))
                  (seq
                   (while (= (nlw-type tail) ,cons*)
                     (let ((cell (nlw-cons (ptr-read-u64 tail 8) p-b)))
                       (seq (ptr-write-u64 end 16 cell)
                            (setq end cell)
                            (setq tail (ptr-read-u64 tail 16)))))
                   (if (= tail ,nil*) head ,(nelisp-wasm-lisp--wta 'listp 'tail)))))
            ,(nelisp-wasm-lisp--wta 'listp 'p-a))))
      (defun nlw-append (p-a p-b)
        (nlw-append-list (nlw-seq-list p-a) p-b))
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
          (if (= v 0)
              (if (= (ptr-read-u64 p-s 24) ,nelisp-wasm-lisp--t) (nlw-decline 8)
                (nlw-error1 ,(nelisp-wasm-lisp--symbol 'void-variable) p-s))
            v)))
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
    (integerp 1 nlw-integerp) (fixnump 1 nlw-fixnump) (numberp 1 nlw-numberp)
    (bignump 1 nlw-bignump) (ash 2 nlw-ash)
    (floatp 1 nlw-floatp) (memql 2 nlw-memql) (eql 2 nlw-eql)
    ;; Primitives of the prelude.
    (nlw---float-abs 1 nlw-float-abs) (nlw---float-sqrt 1 nlw-float-sqrt)
    (nlw---float-trunc 1 nlw-float-trunc)
    (nlw---float-quotient 3 nlw-float-quotient)
    (nlw---format-float 4 nlw-format-float)
    (nlw---parse-float 3 nlw-parse-float)
    (type-of 1 nlw-type-of) (recordp 1 nlw-recordp)
    (make-record 3 nlw-make-record)
    (nlw---new-object 2 nlw-new-object) (nlw---slot 2 nlw-slot)
    (nlw---set-slot 3 nlw-set-slot) (nlw---sxhash 2 nlw-sxhash)
    (nlw---hash-table-object-p 1 nlw-table-p)
    (nlw---record-of-list 2 nlw-record-of-list)
    (nlw---concat-list 1 nlw-concat-list) (nlw---vector-of-list 1 nlw-vector-of-list)
    (nlw---decline 1 nlw-decline-word)
    (natnump 1 nlw-natnump) (symbolp 1 nlw-symbolp)
    (equal 2 nlw-equal) (aref 2 nlw-aref) (aset 3 nlw-aset)
    (length 1 nlw-length) (nth 2 nlw-nth) (nthcdr 2 nlw-nthcdr)
    (reverse 1 nlw-reverse) (nreverse 1 nlw-nreverse)
    (memq 2 nlw-memq) (member 2 nlw-member) (assq 2 nlw-assq)
    (assoc 2 nlw-assoc) (symbol-value 1 nlw-symbol-value) (set 2 nlw-set)
    (% 2 nlw-rem) (mod 2 nlw-mod) (boundp 1 nlw-boundp)
    (functionp 1 nlw-functionp) (signal 2 nlw-lisp-signal) (throw 2 nlw-throw)
    (string= 2 nlw-string-equal) (string-equal 2 nlw-string-equal)
    (string< 2 nlw-string-less) (string-lessp 2 nlw-string-less)
    (upcase 1 nlw-upcase) (downcase 1 nlw-downcase)
    (symbol-name 1 nlw-symbol-name) (intern 1 nlw-intern)
    (number-to-string 1 nlw-number-to-string)
    (make-string 2 nlw-make-string)
    (princ 1 nlw-princ) (prin1 1 nlw-prin1) (terpri 0 nlw-terpri))
  "Primitives with a fixed argument count: (NAME ARITY RUNTIME-FUNCTION).")

(defconst nelisp-wasm-lisp--folds
  '((+ nlw-add 0) (* nlw-mul 1) (- nlw-sub nil) (/ nlw-div nil)
    (max nlw-max nil) (min nlw-min nil)
    (logand nlw-logand -1) (logior nlw-logior 0) (logxor nlw-logxor 0))
  "Variadic arithmetic: (NAME BINARY-FUNCTION IDENTITY).")

(defconst nelisp-wasm-lisp--comparisons
  '((= . nlw-eqn) (< . nlw-lt) (> . nlw-gt) (<= . nlw-le) (>= . nlw-ge)))

;;; Compiler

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

(defun nelisp-wasm-lisp--mentions (symbol tree)
  (cond ((eq tree symbol) t)
        ((consp tree) (or (nelisp-wasm-lisp--mentions symbol (car tree))
                          (nelisp-wasm-lisp--mentions symbol (cdr tree))))))

(defun nelisp-wasm-lisp--captured-p (symbol tree)
  "Non-nil when a lambda inside TREE mentions SYMBOL (quoted data aside).
Such a variable lives in a heap box, so that closures share it."
  (cond ((not (consp tree)) nil)
        ((eq (car tree) 'quote) nil)
        ((and (eq (car tree) 'function) (consp (cadr tree)))
         (nelisp-wasm-lisp--mentions symbol (cadr tree)))
        (t (or (nelisp-wasm-lisp--captured-p symbol (car tree))
               (nelisp-wasm-lisp--captured-p symbol (cdr tree))))))

(defun nelisp-wasm-lisp--lambda-list (arglist)
  "Split ARGLIST into (REQUIRED OPTIONAL REST)."
  (let ((mode 0) required optional rest)
    (dolist (arg arglist)
      (cond ((eq arg '&optional) (setq mode 1))
            ((eq arg '&rest) (setq mode 2))
            ((= mode 0) (push arg required))
            ((= mode 1) (push arg optional))
            (t (setq rest arg))))
    (list (nreverse required) (nreverse optional) rest)))

(defun nelisp-wasm-lisp--destructure (arglist body-function)
  "DSL form taking the parameters of ARGLIST from the list `p-args'.
BODY-FUNCTION is called with the parameter locals and returns the body."
  (pcase-let* ((`(,required ,optional ,rest) (nelisp-wasm-lisp--lambda-list arglist))
               (names nil)
               (steps nil))
    (dolist (_ required)
      (let ((name (nelisp-wasm-lisp--fresh "p")))
        (push name names)
        (push (list name `(seq (if (= p-args ,nelisp-wasm-lisp--nil) (nlw-decline 2) 0)
                               (nlw-car p-args)))
              steps)))
    (dolist (_ optional)
      (let ((name (nelisp-wasm-lisp--fresh "p")))
        (push name names)
        (push (list name '(nlw-car p-args)) steps)))
    (when rest
      (let ((name (nelisp-wasm-lisp--fresh "p")))
        (push name names)
        (push (list name 'p-args) steps)))
    (let ((form (funcall body-function (nreverse names))))
      (unless rest
        (setq form `(seq (if (= p-args ,nelisp-wasm-lisp--nil) 0 (nlw-decline 2))
                         ,form)))
      (let ((last t))
        (dolist (step steps)
          (unless (and last rest)
            (setq form `(seq (setq p-args (nlw-cdr p-args)) ,form)))
          (setq last nil)
          (setq form `(let (,step) ,form))))
      form)))

(defun nelisp-wasm-lisp--bind-params (params names body env)
  "Compile BODY with each of PARAMS bound to the local in NAMES."
  ;; As in GNU's evaluator, a parameter is bound lexically even when a
  ;; `defvar' declares its name.
  (let (boxes)
    (cl-mapc (lambda (param name)
               (if (nelisp-wasm-lisp--captured-p param body)
                   (let ((box (nelisp-wasm-lisp--fresh "b")))
                     (push (list box `(nlw-cons ,name ,nelisp-wasm-lisp--nil)) boxes)
                     (push (cons param (cons 'box box)) env))
                 (push (cons param name) env)))
             params names)
    (let ((form (nelisp-wasm-lisp--body body env)))
      (dolist (box boxes form)
        (setq form `(let (,box) ,form))))))

(defun nelisp-wasm-lisp--params (arglist)
  (cl-remove-if (lambda (a) (memq a '(&optional &rest))) arglist))

(defun nelisp-wasm-lisp--lambda (arglist body env)
  "Lift (lambda ARGLIST . BODY) and return the form making its closure."
  (when (stringp (car body))
    (setq body (if (cdr body) (cdr body) body)))
  (while (memq (car-safe (car body)) '(declare interactive))
    (setq body (cdr body)))
  (let ((code (nelisp-wasm-lisp--fresh "l"))
        (params (nelisp-wasm-lisp--params arglist))
        captured inner)
    (dolist (entry env)
      (when (and (consp (cdr entry))
                 (not (assq (car entry) captured))
                 (not (memq (car entry) params))
                 (nelisp-wasm-lisp--mentions (car entry) body))
        (push entry captured)))
    (setq captured (nreverse captured))
    (let (loads)
      (cl-loop for entry in captured for i from 0
               do (let ((box (nelisp-wasm-lisp--fresh "c")))
                    (push (list box `(ptr-read-u64 p-clo ,(+ 24 (* 8 i)))) loads)
                    (push (cons (car entry) (cons 'box box)) inner)))
      (let ((form (nelisp-wasm-lisp--destructure
                   arglist
                   (lambda (names)
                     (nelisp-wasm-lisp--bind-params params names body inner)))))
        (dolist (load loads)
          (setq form `(let (,load) ,form)))
        (push `(defun ,code (p-clo p-args) ,(nelisp-wasm-lisp--counted form))
              nelisp-wasm-lisp--lambdas)))
    (let ((closure (nelisp-wasm-lisp--fresh "k")))
      `(let ((,closure (nlw-make-closure (addr-of ,code) ,(length captured))))
         (seq ,@(cl-loop for entry in captured for i from 0
                         collect `(ptr-write-u64 ,closure ,(+ 24 (* 8 i))
                                                 ,(cdr (cdr entry))))
              ,closure)))))

(defun nelisp-wasm-lisp--wrapper (symbol)
  "Return the DSL form making the function object of SYMBOL, or nil."
  (let ((user (assq symbol nelisp-wasm-lisp--functions))
        (prim (assq symbol nelisp-wasm-lisp--primitives))
        (args '(a b c)))
    (cond
     (user
      (let ((code (nelisp-wasm-lisp--fresh "w")))
        (push `(defun ,code (p-clo p-args)
                 ,(nelisp-wasm-lisp--destructure
                   (cddr user)
                   (lambda (names) `(,(cadr user) ,@names))))
              nelisp-wasm-lisp--lambdas)
        `(nlw-make-closure (addr-of ,code) 0)))
     (t
      (let ((lambda
             (cond
              (prim (let ((params (seq-take args (nth 1 prim))))
                      `(,params (,symbol ,@params))))
              ((memq symbol '(null not atom vectorp stringp 1+ 1-))
               `((a) (,symbol a)))
              ((memq symbol '(eq = < > <= >= /=)) `((a b) (,symbol a b)))
              ((memq symbol '(+ * logand logior logxor))
               `((&rest r)
                 (let ((s (,symbol)))
                   (while r (setq s (,symbol s (car r))) (setq r (cdr r)))
                   s)))
              ((memq symbol '(- / max min))
               `((a &rest r)
                 (if r
                     (let ((s a))
                       (while r (setq s (,symbol s (car r))) (setq r (cdr r)))
                       s)
                   (,symbol a))))
              ((eq symbol 'list) '((&rest r) r))
              ((eq symbol 'concat) '((&rest r) (nlw---concat-list r)))
              ((eq symbol 'vector) '((&rest r) (nlw---vector-of-list r)))
              ((eq symbol 'record) '((a &rest r) (nlw---record-of-list a r)))
              ((eq symbol 'funcall) '((f &rest r) (apply f r))))))
        (cond
         (lambda
           (nelisp-wasm-lisp--lambda
            (car lambda) (list (macroexpand-all (cadr lambda))) nil))
         ;; GNU has it and this subset does not: 1 marks a function, 2
         ;; anything else callable.  Calling either declines.
         ((fboundp symbol) (if (functionp (symbol-function symbol)) 1 2))))))))

(defvar nelisp-wasm-lisp--prelude nil "The forms of the prelude file.")

(defconst nelisp-wasm-lisp--directory
  (file-name-directory (or load-file-name buffer-file-name default-directory)))

(defun nelisp-wasm-lisp--prelude ()
  (or nelisp-wasm-lisp--prelude
      (with-temp-buffer
        (insert-file-contents (expand-file-name "nelisp-wasm-lisp-prelude.el"
                                                nelisp-wasm-lisp--directory))
        (let (forms)
          (condition-case nil
              (while t (push (read (current-buffer)) forms))
            (end-of-file nil))
          (setq nelisp-wasm-lisp--prelude (nreverse forms))))))

(defun nelisp-wasm-lisp--library-name (symbol)
  "The GNU name the prelude definition SYMBOL implements, or nil."
  (let ((name (symbol-name symbol)))
    (and (string-match "\\`nlw--\\([^-].*\\)" name)
         (intern (match-string 1 name)))))

(defun nelisp-wasm-lisp--library (forms)
  "Return the prelude definitions that the program FORMS needs."
  (let ((definitions (make-hash-table :test 'eq))
        (seen (make-hash-table :test 'eq))
        ;; `error' and `message' format without naming the function.
        (needed (list 'error 'format-message))
        (tree forms)
        chosen)
    (dolist (form (nelisp-wasm-lisp--prelude))
      (when (eq (car-safe form) 'defun)
        ;; The library calls itself by either name.
        (puthash (nth 1 form) form definitions)
        (let ((gnu (nelisp-wasm-lisp--library-name (nth 1 form))))
          (when gnu (puthash gnu form definitions)))))
    (cl-labels ((walk (tree)
                  (while (consp tree)
                    (walk (car tree))
                    (setq tree (cdr tree)))
                  (when (and tree (symbolp tree) (not (gethash tree seen)))
                    (puthash tree t seen)
                    (push tree needed))))
      (walk (mapcar (lambda (form)
                      (if (eq (car-safe form) 'defmacro) nil
                        (macroexpand-all form)))
                    tree))
      (dolist (name (copy-sequence needed)) (puthash name t seen))
      (while needed
        (let ((definition (gethash (pop needed) definitions)))
          (when (and definition (not (memq definition chosen)))
            (push definition chosen)
            ;; `macroexpand-all' reveals the calls macros make.
            (walk (macroexpand-all (cons 'progn (cdddr definition)))))))
      chosen)))

(defun nelisp-wasm-lisp--library-function (name)
  "The DSL function implementing the GNU function NAME."
  (cadr (assq name nelisp-wasm-lisp--functions)))

(defun nelisp-wasm-lisp--struct (form structs)
  "Parse the `cl-defstruct' FORM into a plist, given the earlier STRUCTS."
  (let* ((head (cadr form))
         (name (if (consp head) (car head) head))
         (options (and (consp head) (cdr head)))
         (conc (format "%s-" name))
         (copier (intern (format "copy-%s" name)))
         (predicate (intern (format "%s-p" name)))
         parent constructors no-default slots)
    (dolist (option options)
      (pcase option
        (`(:conc-name ,c) (setq conc (if c (format "%s" c) "")))
        (`(:copier ,c) (setq copier c))
        (`(:predicate ,c) (setq predicate c))
        (`(:constructor nil) (setq no-default t))
        (`(:constructor ,c) (push (list c t) constructors))
        (`(:constructor ,c ,args . ,_) (push (list c nil args) constructors))
        (`(:include ,p)
         (setq parent (cl-find p structs :key (lambda (s) (plist-get s :name))))
         (unless parent (nelisp-wasm-lisp--unsupported :include p)))
        (_ (nelisp-wasm-lisp--unsupported :struct-option option))))
    (dolist (slot (cddr form))
      (unless (stringp slot)
        (push (pcase (if (consp slot) slot (list slot))
                (`(,n) (list n nil nil))
                (`(,n ,default . ,props) (list n default (plist-get props :read-only))))
              slots)))
    (unless (or no-default (cl-some (lambda (c) (cadr c)) constructors))
      (push (list (intern (format "make-%s" name)) t) constructors))
    (list :name name :conc conc :copier copier :predicate predicate
          :constructors (nreverse constructors)
          :parent (and parent (plist-get parent :name))
          :slots (append (and parent (plist-get parent :slots)) (nreverse slots)))))

(defun nelisp-wasm-lisp--struct-constructor (name struct constructor)
  (pcase-let ((`(,function ,keyword ,arglist) constructor)
              (slots (plist-get struct :slots)))
    (if keyword
        (let ((keys (mapcar (lambda (s) (intern (format ":%s" (car s)))) slots)))
          `(defun ,function (&rest nlw--args)
             (nlw---check-keys nlw--args ',keys)
             (let* ,(cl-loop for slot in slots for key in keys
                             collect `(,(car slot)
                                       (if (nlw---plist-tail nlw--args ,key)
                                           (nlw---plist-get nlw--args ,key)
                                         ,(cadr slot))))
               (record ',name ,@(mapcar #'car slots)))))
      (pcase-let ((`(,required ,optional ,rest)
                   (nelisp-wasm-lisp--lambda-list arglist)))
        (when (cl-some #'consp (append required optional))
          (nelisp-wasm-lisp--unsupported :constructor-default arglist))
        (let ((bound (append required optional (and rest (list rest)))))
          `(defun ,function (,@required ,@(and (or optional rest) '(&rest nlw--args)))
             (let* (,@(cl-loop for var in optional
                               for slot = (assq var slots)
                               collect `(,var (if nlw--args (pop nlw--args)
                                                ,(cadr slot))))
                    ,@(and rest `((,rest nlw--args)))
                    ,@(cl-loop for slot in slots
                               unless (memq (car slot) bound)
                               collect `(,(car slot) ,(cadr slot))))
               (record ',name ,@(mapcar #'car slots)))))))))

(defun nelisp-wasm-lisp--expand-structs (forms)
  "Replace each `cl-defstruct' in FORMS by the functions it defines.
Their `setf' methods are defined in the host, for `macroexpand-all'."
  (let (structs)
    (dolist (form forms)
      (when (eq (car-safe form) 'cl-defstruct)
        (push (nelisp-wasm-lisp--struct form structs) structs)))
    (setq structs (nreverse structs))
    (cl-loop
     for form in forms
     append
     (if (not (eq (car-safe form) 'cl-defstruct))
         (list form)
       (let* ((name (if (consp (cadr form)) (car (cadr form)) (cadr form)))
              (struct (cl-find name structs :key (lambda (s) (plist-get s :name))))
              (tags (list name)))
         ;; The structures that include this one pass its predicate.
         (dolist (s structs)
           (when (memq (plist-get s :parent) tags)
             (push (plist-get s :name) tags)))
         (append
          (mapcar (lambda (c) (nelisp-wasm-lisp--struct-constructor name struct c))
                  (plist-get struct :constructors))
          (when (plist-get struct :predicate)
            `((defun ,(plist-get struct :predicate) (x)
                (and (recordp x) (if (memq (aref x 0) ',tags) t nil)))))
          (when (plist-get struct :copier)
            `((defun ,(plist-get struct :copier) (x) (nlw--copy-sequence x))))
          (cl-loop
           for slot in (plist-get struct :slots) for index from 1
           for accessor = (intern (format "%s%s" (plist-get struct :conc) (car slot)))
           do (let ((tags tags) (name name) (index index)
                    (read-only (nth 2 slot)) (accessor accessor))
                (put accessor 'gv-expander
                     (lambda (do x)
                       (macroexp-let2 nil v x
                         (funcall do `(,accessor ,v)
                                  (lambda (value)
                                    (if read-only
                                        `(error "%s is a read-only slot"
                                                ',accessor)
                                      `(nlw---struct-set ,v ',tags ',name
                                                         ,index ,value))))))))
           collect `(defun ,accessor (x)
                      (nlw---struct-ref x ',tags ',name ,index))))))))) 

(defun nelisp-wasm-lisp--resolver ()
  "Return the defun mapping a symbol object to its function object, or 0."
  (let ((form 0) done)
    ;; Making a wrapper can add symbols, hence the fixed point.
    (let (symbol)
      (while (setq symbol
                   (catch 'next
                     (maphash (lambda (key _)
                                (when (and (symbolp key) (not (memq key done)))
                                  (throw 'next key)))
                              nelisp-wasm-lisp--objects)
                     nil))
        (push symbol done)
        (let ((wrapper (nelisp-wasm-lisp--wrapper symbol)))
          (when wrapper
            (setq form `(if (= p-s ,(nelisp-wasm-lisp--symbol symbol))
                            ,wrapper ,form))))))
    `(defun nlw-resolve (p-s) ,form)))

(defun nelisp-wasm-lisp--variable (symbol env)
  (cond
   ((or (null symbol) (eq symbol t) (keywordp symbol))
    (nelisp-wasm-lisp--symbol symbol))
   ((assq symbol env)
    (let ((place (cdr (assq symbol env))))
      (if (consp place) `(ptr-read-u64 ,(cdr place) 8) place)))
   ((memq symbol '(most-positive-fixnum most-negative-fixnum))
    (nelisp-wasm-lisp--fixnum (symbol-value symbol)))
   ;; A variable of GNU's that the program does not define has a value there.
   ((and (boundp symbol) (not (memq symbol nelisp-wasm-lisp--specials)))
    (nelisp-wasm-lisp--unsupported :variable symbol))
   (t `(nlw-symbol-value ,(nelisp-wasm-lisp--symbol symbol)))))

(defun nelisp-wasm-lisp--set (symbol value env)
  "DSL form storing the DSL form VALUE into the variable SYMBOL."
  (let ((place (cdr (assq symbol env))))
    (cond
     ((or (null symbol) (eq symbol t) (keywordp symbol))
      `(nlw-set ,(nelisp-wasm-lisp--symbol symbol) ,value))
     ((null place) `(nlw-set ,(nelisp-wasm-lisp--symbol symbol) ,value))
     ((consp place)
      `(seq (ptr-write-u64 ,(cdr place) 8 ,value) (ptr-read-u64 ,(cdr place) 8)))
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
          (cond
           ((nelisp-wasm-lisp--specialp var)
            (push (cons var name) dynamic))
           ((nelisp-wasm-lisp--captured-p var body)
            (setcar values `(nlw-cons ,value ,nelisp-wasm-lisp--nil))
            (push (cons var (cons 'box name)) inner))
           (t (push (cons var name) inner)))))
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
        (pcase-let ((`(,required ,optional ,rest)
                     (nelisp-wasm-lisp--lambda-list (cddr user))))
          (let ((fixed (+ (length required) (length optional))))
            (arity (and (>= count (length required)) (or rest (<= count fixed))))
            (nelisp-wasm-lisp--bind
             values env
             (lambda (names)
               `(,(cadr user)
                 ,@(seq-take names fixed)
                 ,@(make-list (max 0 (- fixed count)) nelisp-wasm-lisp--nil)
                 ,@(and rest (list (nelisp-wasm-lisp--list
                                    (nthcdr fixed names))))))))))
       (prim
        (arity (= count (nth 1 prim)))
        `(,(nth 2 prim) ,@values))
       ((memq head '(null not))
        (arity (= count 1))
        `(nlw-bool (= ,(car values) ,nelisp-wasm-lisp--nil)))
       ((eq head 'eq)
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
              ('- `(nlw-neg ,(car values)))
              ('/ `(nlw-div ,(nelisp-wasm-lisp--fixnum 1) ,(car values)))
              ((or 'max 'min) `(,function ,(car values) ,(car values)))
              (_ `(,function ,(nelisp-wasm-lisp--fixnum identity) ,(car values)))))
           ((= count 2) `(,function ,@values))
           (t
            ;; GNU evaluates every argument before the first operation.
            (nelisp-wasm-lisp--bind
             values env
             (lambda (names)
               (let ((form (if (eq head '/)
                               `(nlw-contagion ,(car names)
                                               ,(nelisp-wasm-lisp--list (cdr names)))
                             (car names))))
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
       ((eq head 'record)
        (arity (>= count 1))
        `(nlw-record-of-list ,(car values) ,(nelisp-wasm-lisp--list (cdr values))))
       ((eq head 'vector)
        (nelisp-wasm-lisp--bind
         values env
         (lambda (names)
           (let ((v (nelisp-wasm-lisp--fresh "v")))
             `(let ((,v (nlw-make-vector-n ,count)))
                (seq ,@(cl-loop for name in names for i from 0
                                collect `(ptr-write-u64 ,v ,(+ 16 (* 8 i)) ,name))
                     ,v))))))
       ((memq head '(error user-error message))
        (arity (>= count 1))
        (nelisp-wasm-lisp--bind
         values env
         (lambda (names)
           (let ((text `(,(nelisp-wasm-lisp--library-function 'format-message)
                         ,(car names) ,(nelisp-wasm-lisp--list (cdr names)))))
             (if (eq head 'message)
                 (let ((m (nelisp-wasm-lisp--fresh "m")))
                   `(let ((,m ,text)) (seq (nlw-write ,m 1) ,m)))
               `(nlw-error1 ,(nelisp-wasm-lisp--symbol head) ,text))))))
       ((memq head '(concat mapconcat))
        (nelisp-wasm-lisp--bind
         values env
         (lambda (names)
           (if (eq head 'concat)
               (let ((acc nelisp-wasm-lisp--nil))
                 (dolist (name names `(nlw-finish ,acc))
                   (setq acc `(nlw-add-sequence ,acc ,name))))
             (arity (memq count '(2 3)))
             `(nlw-mapconcat ,(car names) ,(cadr names)
                             ,(or (nth 2 names) (nelisp-wasm-lisp--string "")))))))
       ((eq head 'substring)
        (arity (memq count '(1 2 3)))
        `(nlw-substring ,(car values)
                        ,(or (nth 1 values) nelisp-wasm-lisp--nil)
                        ,(or (nth 2 values) nelisp-wasm-lisp--nil)))
       ((eq head 'prin1-to-string)
        (arity (memq count '(1 2)))
        `(nlw-prin1-to-string ,(car values)
                              ,(or (nth 1 values) nelisp-wasm-lisp--nil)))
       ((eq head 'funcall)
        (arity (>= count 1))
        (nelisp-wasm-lisp--bind
         values env
         (lambda (names)
           `(nlw-funcall ,(car names) ,(nelisp-wasm-lisp--list (cdr names))))))
       ((eq head 'apply)
        (arity (>= count 2))
        (nelisp-wasm-lisp--bind
         values env
         (lambda (names)
           (let ((list `(nlw-spread ,(car (last names)))))
             (dolist (name (cdr (reverse (cdr names))))
               (setq list `(nlw-cons ,name ,list)))
             `(nlw-funcall ,(car names) ,list)))))
       ((memq head '(mapcar mapc))
        (arity (= count 2))
        `(,(if (eq head 'mapcar) 'nlw-mapcar 'nlw-mapc) ,@values))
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
   ((or (numberp form) (stringp form) (vectorp form))
    (nelisp-wasm-lisp--constant form))
   ((and (consp form) (eq (car-safe (car form)) 'lambda))
    (nelisp-wasm-lisp--call 'funcall (cons (list 'function (car form)) (cdr form)) env))
   ((not (and (consp form) (symbolp (car form))))
    (nelisp-wasm-lisp--unsupported :form form))
   (t
    (let ((head (car form))
          (args (cdr form)))
      (pcase head
        ('quote (nelisp-wasm-lisp--constant (car args)))
        ('catch (nelisp-wasm-lisp--catch (car args) (cdr args) env))
        ('unwind-protect
         (nelisp-wasm-lisp--unwind-protect (car args) (cdr args) env))
        ('condition-case
         (nelisp-wasm-lisp--condition-case (car args) (cadr args) (cddr args) env))
        ('function
         (pcase (car args)
           (`(lambda ,arglist . ,body) (nelisp-wasm-lisp--lambda arglist body env))
           ((and (pred symbolp) name) (nelisp-wasm-lisp--symbol name))
           (_ (nelisp-wasm-lisp--unsupported :function (car args)))))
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
         (params (nelisp-wasm-lisp--params arglist))
         (names (mapcar (lambda (_) (nelisp-wasm-lisp--fresh "p")) params)))
    (when (stringp (car body))
      (setq body (if (cdr body) (cdr body) body)))
    (while (memq (car-safe (car body)) '(declare interactive))
      (setq body (cdr body)))
    (let ((form (nelisp-wasm-lisp--bind-params
                 params names (mapcar #'macroexpand-all body) nil)))
      `(defun ,(cadr entry) ,names
         ;; Calls of the program's functions count towards
         ;; `max-lisp-eval-depth'; the prelude's stand for subrs.
         ,(if (string-prefix-p "nlw--" (symbol-name name))
              form
            (nelisp-wasm-lisp--counted form))))))

(defun nelisp-wasm-lisp--depth-cell ()
  (+ nelisp-wasm-lisp--gc-cells 96))

(defun nelisp-wasm-lisp--counted (form)
  "FORM, the body of a function, run one level of Lisp nesting deeper."
  (let ((result (nelisp-wasm-lisp--fresh "r"))
        (cell (nelisp-wasm-lisp--depth-cell)))
    `(seq (nlw-enter)
          (let ((,result ,form))
            (seq (ptr-write-u64 ,cell 0 (- (ptr-read-u64 ,cell 0) 1))
                 ,result)))))

(defun nelisp-wasm-lisp--keep-depth (form)
  "FORM, restoring the nesting depth after a non-local exit inside it."
  (let ((depth (nelisp-wasm-lisp--fresh "d"))
        (result (nelisp-wasm-lisp--fresh "r"))
        (cell (nelisp-wasm-lisp--depth-cell)))
    `(let ((,depth (ptr-read-u64 ,cell 0)))
       (let ((,result ,form))
         (seq (ptr-write-u64 ,cell 0 ,depth) ,result)))))

(defun nelisp-wasm-lisp--too-deep ()
  "The form signaling that the shadow stack is full, without allocating."
  `(throw 0 ,(nelisp-wasm-lisp--constant
              (list nil 'excessive-lisp-nesting 1601))))

;;;###autoload
(defun nelisp-wasm-lisp-compile (forms file)
  "Compile FORMS, a program in the Lisp subset, to the wasm module FILE.
The program is `defun', `defvar', `defmacro', `require', `define-error',
`nlw-import' and `nlw-test' forms.  The
module exports `nlw-run', taking K and returning (OK . VALUE) for the
K-th `nlw-test' form, or (nil . CONDITION) when it signals.  Return the
number of test forms."
  (nelisp-wasm-lisp--reset)
  ;; Host evaluation must precede the static symbols that read it, and
  ;; the macros their expansion.
  (dolist (form forms)
    (when (memq (car-safe form) '(define-error defmacro))
      (eval form t)))
  (setq nelisp-wasm-lisp--functions nil
        nelisp-wasm-lisp--specials nil
        nelisp-wasm-lisp--lambdas nil
        nelisp-wasm-lisp--counter 0)
  (setq forms (nelisp-wasm-lisp--expand-structs forms))
  (dolist (form forms)
    (when (memq (car-safe form) '(defvar defconst))
      (push (nth 1 form) nelisp-wasm-lisp--specials)))
  ;; GNU's limit on nesting, which the program may change.
  (push 'max-lisp-eval-depth nelisp-wasm-lisp--specials)
  (nelisp-wasm-lisp--patch
   (+ (nelisp-wasm-lisp--symbol 'max-lisp-eval-depth) 16)
   (nelisp-wasm-lisp--fixnum 1600))
  (let (tests defuns imports
              ;; The expander must not turn a call binding one of these into `let'.
              (lexical-binding t)
              (macroexp--dynvars
               (append nelisp-wasm-lisp--specials
                       (bound-and-true-p macroexp--dynvars))))
    (dolist (form (append forms (nelisp-wasm-lisp--library forms)))
      (pcase form
        (`(defmacro . ,_) nil)
        ;; (nlw-import NAME ((VAR TYPE)...) RESULT BODY...): BODY is the
        ;; definition for a normal runtime; here the host provides NAME.
        (`(nlw-import ,name ,arguments ,result . ,_)
         (push (cons name (cons (nelisp-wasm-lisp--fresh "i")
                                (mapcar #'car arguments)))
               nelisp-wasm-lisp--functions)
         (push (list name arguments result) imports))
        ;; The condition names are static data, so defining them here is enough.
        (`(define-error . ,_) nil)
        (`(defun ,name ,arglist . ,body)
         (let ((entry (cons (nelisp-wasm-lisp--fresh "u") arglist))
               (gnu (nelisp-wasm-lisp--library-name name)))
           (push (cons name entry) nelisp-wasm-lisp--functions)
           ;; A library function also answers to its GNU name, unless
           ;; the program defines that itself.
           (when (and gnu (not (assq gnu nelisp-wasm-lisp--functions)))
             (setq nelisp-wasm-lisp--functions
                   (append nelisp-wasm-lisp--functions (list (cons gnu entry))))))
         (push (list name arglist body) defuns))
        (`(nlw-test ,test) (push (cons nil test) tests))
        (`(require ,(and feature `(quote ,name))) (ignore feature) (require name))
        (`(,(or 'defvar 'defconst) ,name . ,value)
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
           (stubs (mapcar (lambda (i) (apply #'nelisp-wasm-lisp--import i))
                          (nreverse imports)))
           (mains
            (cl-loop for test in tests for k from 0
                     collect `(defun ,(intern (format "nlw-form%d" k)) ()
                                (seq
                                 (ptr-write-u64 ,nelisp-wasm-lisp--catches 0
                                                ,nelisp-wasm-lisp--nil)
                                 (ptr-write-u64 ,(nelisp-wasm-lisp--depth-cell) 0 0)
                                 ;; A head of 0 tells the host not to print.
                                 (nlw-cons
                                  ,(if (car test) 0 nelisp-wasm-lisp--t)
                                  ,(nelisp-wasm-lisp--expr
                                    (macroexpand-all (cdr test)) nil))))))
           (dispatch `(nlw-decline 5)))
      (dotimes (k (length tests))
        (setq dispatch `(if (= p-k ,k) (,(intern (format "nlw-form%d" k)))
                          ,dispatch)))
      (let* ((runtime (append nelisp-wasm-lisp--runtime
                              (nelisp-wasm-lisp--function-runtime)
                              (nelisp-wasm-lisp--condition-runtime)
                              (nelisp-wasm-lisp--string-runtime)
                              (nelisp-wasm-lisp--object-runtime)
                              (nelisp-wasm-lisp--host-runtime)
                              (nelisp-wasm-lisp--data-runtime)
                              (nelisp-wasm-lisp-gc-runtime
                               nelisp-wasm-lisp--gc-cells
                               (nelisp-wasm-lisp--too-deep))))
             (run `(defun nlw-run-form (p-k) (catch 0 ,dispatch)))
             ;; After every other form: it covers the symbols they used.
             (resolver (nelisp-wasm-lisp--resolver))
             (blob (nelisp-wasm-lisp--blob)))
        (nelisp-aot-compile-to-object
         `(seq (data-blob nlw-static ,blob data)
               ,@(nelisp-wasm-lisp-gc-root
                  `(,@runtime ,resolver ,@stubs ,@user
                              ,@(nreverse nelisp-wasm-lisp--lambdas) ,@mains ,run)
                  nelisp-wasm-lisp--gc-cells)
               (defun nlw-run (p-k) (seq (nlw-gc-reset) (nlw-run-form p-k))))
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
                                               (memq (nth 1 f)
                                                     '(nlw-test nlw-import))))
                              (nreverse forms)))
    (nelisp-wasm-lisp-compile forms file)))

(provide 'nelisp-wasm-lisp)

;;; nelisp-wasm-lisp.el ends here
