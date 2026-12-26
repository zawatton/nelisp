;;; nelisp-embed-serve.el --- Serve a host program from inside a library -*- lexical-binding: t; -*-

;; Doc 257 step c.  This is the Lisp side of a library that contains the
;; runtime.  The loader (lisp/nelisp-embed.el) runs it on the stack of the
;; runtime and switches between that stack and the stack of the caller.
;; It waits for a request, answers it and switches back.
;;
;; A request is five words: operation, name, arguments, count, result.
;; A value is four words: type, scalar, data, size.
;; Registry words used here: 64 and 72 the two stack pointers, 80 the
;; error message, 88 `malloc', 96 `free', 104 to 136 a pending callback.

;;; Code:

(declare-function nelisp--float-word-half "ext:nelisp-runtime")
(declare-function ptr-write-u32 "ext:nelisp-runtime")
(declare-function ptr-write-u64 "ext:nelisp-runtime")
(declare-function ptr-read-bytes "ext:nelisp-runtime")
(declare-function ptr-write-u8 "ext:nelisp-runtime")
(declare-function ptr-write-bytes "ext:nelisp-runtime")
(declare-function ptr-read-u64 "ext:nelisp-runtime")
(declare-function ptr-read-u32 "ext:nelisp-runtime")
(declare-function ptr-call "ext:nelisp-runtime")

(defvar nelisp-embed--registry 0)
(defvar nelisp-embed--swap 0)
(defvar nelisp-embed--handles (make-hash-table))
(defvar nelisp-embed--next-handle 0)

(defvar nelisp-embed--requests 0)

(define-error 'nelisp-embed-exit "The program asked to exit" nil)

(defun nelisp-embed--c (function &optional a b c)
  "Call the C FUNCTION at an address with up to three word arguments."
  (ptr-call function (or a 0) (or b 0) (or c 0) 0 0 0))

(defun nelisp-embed--int64 (address)
  "Return the signed 64-bit integer at ADDRESS."
  (let ((low (ptr-read-u32 address 0))
        (high (ptr-read-u32 address 4)))
    (+ (* (if (< high #x80000000) high (- high 4294967296)) 4294967296) low)))

(defun nelisp-embed--yield (status)
  "Give STATUS to the caller and return its next request."
  (nelisp-embed--c nelisp-embed--swap (+ nelisp-embed--registry 64)
                   (+ nelisp-embed--registry 72) status))

(defun nelisp-embed--malloc (size)
  (let ((p (nelisp-embed--c (ptr-read-u64 nelisp-embed--registry 88) (max size 1))))
    (if (= p 0) (signal 'memory-full nil) p)))

(defun nelisp-embed--copy (string)
  "Copy the bytes of STRING, with a NUL after them, into malloc memory."
  (let* ((size (length string))
         (p (nelisp-embed--malloc (1+ size))))
    (ptr-write-bytes p string)
    (ptr-write-u8 p size 0)
    p))

(defun nelisp-embed--scale (x exponent)
  "Return the float X times two to the power EXPONENT."
  (while (>= exponent 30) (setq x (* x 1073741824.0) exponent (- exponent 30)))
  (while (<= exponent -30) (setq x (/ x 1073741824.0) exponent (+ exponent 30)))
  (if (>= exponent 0) (* x (ash 1 exponent)) (/ x (ash 1 (- exponent)))))

(defun nelisp-embed--float (address)
  "Return the float whose IEEE bits are at ADDRESS."
  (let* ((low (ptr-read-u32 address 0))
         (high (ptr-read-u32 address 4))
         (sign (if (= 0 (logand high #x80000000)) 1.0 -1.0))
         (exponent (logand (ash high -20) 2047))
         (mantissa (+ (* (logand high #xfffff) 4294967296) low)))
    (cond ((= exponent 2047) (* sign (if (= mantissa 0) 1.0e+INF 0.0e+NaN)))
          ((= exponent 0)
           (* sign (nelisp-embed--scale (float mantissa) -1074)))
          (t (* sign (nelisp-embed--scale
                      (float (+ mantissa 4503599627370496))
                      (- exponent 1075)))))))

(defun nelisp-embed--read (value)
  "Return the Lisp object of the C VALUE.  Its memory stays the caller's."
  (let ((type (ptr-read-u64 value 0))
        (scalar (ptr-read-u64 value 8))
        (data (ptr-read-u64 value 16))
        (size (ptr-read-u64 value 24)))
    (cond
     ((= type 0) nil)
     ((= type 1) t)
     ((= type 2) (nelisp-embed--int64 (+ value 8)))
     ((= type 3) (nelisp-embed--float (+ value 8)))
     ((= type 4) (decode-coding-string (ptr-read-bytes data size) 'utf-8))
     ((= type 5) (ptr-read-bytes data size))
     ((= type 6) (let ((vector (make-vector size nil)) (i 0))
                   (while (< i size)
                     (aset vector i (nelisp-embed--read (+ data (* i 32))))
                     (setq i (1+ i)))
                   vector))
     ((= type 7) (let ((found (gethash scalar nelisp-embed--handles
                                       'nelisp-embed--none)))
                   (if (eq found 'nelisp-embed--none)
                       (signal 'args-out-of-range (list 'handle scalar))
                     found)))
     ((= type 8) (nelisp-embed--callback scalar data))
     (t (signal 'args-out-of-range (list 'value-type type))))))

(defun nelisp-embed--write (object value)
  "Store OBJECT in the C VALUE, with memory that the caller frees."
  (let ((type 0) (scalar 0) (data 0) (size 0))
    (cond
     ((null object))
     ((eq object t) (setq type 1))
     ((floatp object)
      (setq type 3))
     ((and (integerp object)
           (<= -9223372036854775808 object) (<= object 9223372036854775807))
      (setq type 2 scalar object))
     ((stringp object)
      (let ((bytes (if (multibyte-string-p object)
                       (encode-coding-string object 'utf-8)
                     object)))
        (setq type (if (multibyte-string-p object) 4 5)
              size (length bytes)
              data (nelisp-embed--copy bytes))))
     ((vectorp object)
      (let ((i 0))
        (setq type 6 size (length object)
              data (nelisp-embed--malloc (* 32 size)))
        (while (< i size)
          (nelisp-embed--write (aref object i) (+ data (* i 32)))
          (setq i (1+ i)))))
     (t
      (setq nelisp-embed--next-handle (1+ nelisp-embed--next-handle))
      (puthash nelisp-embed--next-handle object nelisp-embed--handles)
      (setq type 7 scalar nelisp-embed--next-handle)))
    (ptr-write-u64 value 0 type)
    (cond
     ((= type 3)
      (ptr-write-u32 value 8 (nelisp--float-word-half object 0))
      (ptr-write-u32 value 12 (nelisp--float-word-half object 1)))
     (t
      (ptr-write-u32 value 8 (logand scalar 4294967295))
      (ptr-write-u32 value 12 (logand (ash scalar -32) 4294967295))))
    (ptr-write-u64 value 16 data)
    (ptr-write-u64 value 24 size)))

(defun nelisp-embed--callback (function user)
  "Return a Lisp function that calls the C FUNCTION with USER."
  (lambda (&rest arguments)
    (let* ((count (length arguments))
           (values (nelisp-embed--malloc (* 32 (1+ count))))
           (result (+ values (* 32 count)))
           (i 0))
      (ptr-write-u64 result 0 0)
      (dolist (argument arguments)
        (nelisp-embed--write argument (+ values (* 32 i)))
        (setq i (1+ i)))
      (ptr-write-u64 nelisp-embed--registry 104 function)
      (ptr-write-u64 nelisp-embed--registry 112 user)
      (ptr-write-u64 nelisp-embed--registry 120 values)
      (ptr-write-u64 nelisp-embed--registry 128 count)
      ;; The caller runs FUNCTION, which may call back into the runtime.
      (nelisp-embed--pump (nelisp-embed--yield 100))
      (let ((status (ptr-read-u64 nelisp-embed--registry 136)))
        (prog1 (if (= status 0) (nelisp-embed--read result)
                 (signal 'error (list "C callback failed" status)))
          (setq i 0)
          (while (< i count)
            (nelisp-embed--release (+ values (* 32 i)))
            (setq i (1+ i)))
          (nelisp-embed--c (ptr-read-u64 nelisp-embed--registry 96) values))))))

(defun nelisp-embed--release (value)
  "Free the memory of the C VALUE that this side allocated."
  (let ((type (ptr-read-u64 value 0))
        (data (ptr-read-u64 value 16))
        (size (ptr-read-u64 value 24))
        (i 0))
    (when (= type 6)
      (while (< i size)
        (nelisp-embed--release (+ data (* i 32)))
        (setq i (1+ i))))
    (when (= type 7)
      (remhash (ptr-read-u64 value 8) nelisp-embed--handles))
    (when (memq type '(4 5 6))
      (nelisp-embed--c (ptr-read-u64 nelisp-embed--registry 96) data))))

(defun nelisp-embed--fail (status condition)
  "Keep the text of CONDITION for `last_error' and return STATUS."
  (let ((text (condition-case nil (error-message-string condition)
                (error (symbol-name (car condition))))))
    (ptr-write-u64 nelisp-embed--registry 80
                   (nelisp-embed--copy
                    (encode-coding-string
                     (format "%s: %s" (car condition) text) 'utf-8)))
    status))

(defun nelisp-embed--request (request)
  "Carry out REQUEST and return its status."
  (let ((operation (ptr-read-u64 request 0))
        (name (ptr-read-u64 request 8))
        (arguments (ptr-read-u64 request 16))
        (count (ptr-read-u64 request 24))
        (result (ptr-read-u64 request 32)))
    (condition-case condition
        (cond
         ((= operation 1)
          (let ((function (intern (decode-coding-string
                                   (ptr-read-bytes name (ptr-read-u64 request 40))
                                   'utf-8)))
                (list nil) (i count))
            (while (> i 0)
              (setq i (1- i))
              (push (nelisp-embed--read (+ arguments (* i 32))) list))
            (let ((value (apply function list)))
              (when (/= result 0) (nelisp-embed--write value result)))
            0))
         ((= operation 2)
          (nelisp-embed--load (decode-coding-string
                               (ptr-read-bytes name count) 'utf-8))
          0)
         ((= operation 3) (run-hooks 'kill-emacs-hook) 0)
         ((= operation 4) (nelisp-embed--release arguments) 0)
         (t (signal 'args-out-of-range (list 'operation operation))))
      (nelisp-embed-exit (nelisp-embed--fail 3 '(nelisp-embed-exit)))
      (no-catch (nelisp-embed--fail 2 condition))
      (memory-full (nelisp-embed--fail 6 condition))
      (quit (nelisp-embed--fail 1 '(quit)))
      (error (nelisp-embed--fail 1 condition)))))

(defun nelisp-embed--load (source)
  "Evaluate every form of SOURCE with lexical binding."
  (with-temp-buffer
    (insert source)
    (goto-char (point-min))
    (condition-case nil
        (while t (eval (read (current-buffer)) t))
      (end-of-file nil))))

(defun nelisp-embed--pump (request)
  "Answer requests, from REQUEST on, until one ends a callback."
  (while (/= (ptr-read-u64 request 0) 5)
    (let ((status (nelisp-embed--request request)))
      ;; A restored heap collects late.  Collect now and then, so that a
      ;; program that calls forever does not grow without bound.
      (setq nelisp-embed--requests (1+ nelisp-embed--requests))
      (when (>= nelisp-embed--requests 20000)
        (setq nelisp-embed--requests 0)
        (garbage-collect))
      (setq request (nelisp-embed--yield status)))))

(defun nelisp-embed--serve (registry)
  "Serve the requests of the program that uses the registry at REGISTRY."
  (setq nelisp-embed--registry registry
        nelisp-embed--swap (ptr-read-u64 registry 56))
  (fset 'kill-emacs (lambda (&rest _) (signal 'nelisp-embed-exit nil)))
  (let ((request (nelisp-embed--yield 0)))
    (while t
      (nelisp-embed--pump request)
      ;; An end of callback without a callback.
      (setq request (nelisp-embed--yield 5)))))

;;; nelisp-embed-serve.el ends here
