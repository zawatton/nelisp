;;; nelisp-os-ioctl.el --- ioctl(2) and fixed-address byte buffers -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Loaded on demand; not part of any preloaded image.  It is written for
;; user-space device drivers: `nelisp-os-ioctl' passes a pointer to a
;; buffer which the kernel reads and writes in place, and a buffer lives
;; outside the NeLisp heap, so its address never changes until it is freed.
;;
;; Buffers reuse the anonymous mappings of `nl-ffi-memory'.  There is no
;; finalizer in this runtime: a buffer which nobody frees stays mapped until
;; the process exits.  Prefer `nelisp-os-with-buffer'.
;;
;; ARCHITECTURE DEPENDENT: Linux x86-64 only.  The system call number of
;; ioctl (16), the little-endian byte order, the 8 byte pointer size and
;; the unaligned access allowed by `ptr-read-u32' all depend on it.

;;; Code:

(require 'nl-ffi-memory)

(declare-function syscall-direct "ext:nelisp" (nr a b c d e f))
(declare-function ptr-read-u8 "ext:nelisp" (address offset))
(declare-function ptr-read-u32 "ext:nelisp" (address offset))
(declare-function ptr-write-u8 "ext:nelisp" (address offset value))
(declare-function ptr-write-u32 "ext:nelisp" (address offset value))

(define-error 'nelisp-os-unsupported
  "nelisp-os ioctl and buffers are not supported on this system")

(defconst nelisp-os--sys-ioctl 16
  "Number of the ioctl system call.  Linux x86-64 only.")

(defconst nelisp-os--buffer-max-size (ash 1 40)
  "Largest size accepted by `nelisp-os-buffer-make'.")

(defconst nelisp-os--buffer-marker (make-symbol "nelisp-os-buffer"))

(defun nelisp-os--require-supported ()
  "Signal `nelisp-os-unsupported' unless this is NeLisp on Linux x86-64."
  (unless (and (eq system-type 'gnu/linux)
               (stringp system-configuration)
               (string-match-p "\\`x86_64" system-configuration)
               (fboundp 'syscall-direct))
    (signal 'nelisp-os-unsupported
            (list system-type system-configuration))))

;;; Buffers

(defun nelisp-os-buffer-p (object)
  "Non-nil if OBJECT is a buffer made by `nelisp-os-buffer-make'.
It stays non-nil after the buffer is freed."
  (and (vectorp object)
       (= (length object) 4)
       (eq (aref object 0) nelisp-os--buffer-marker)))

(defun nelisp-os-buffer-live-p (object)
  "Non-nil if OBJECT is a buffer which has not been freed."
  (and (nelisp-os-buffer-p object)
       (aref object 3)
       t))

(defun nelisp-os--live (buffer)
  "Return BUFFER, or signal if it is not a live buffer."
  (unless (nelisp-os-buffer-live-p buffer)
    (signal 'wrong-type-argument (list 'nelisp-os-buffer-live-p buffer)))
  buffer)

(defun nelisp-os-buffer-make (size)
  "Return a new buffer of SIZE zero bytes at a fixed address.
SIZE is a positive integer.  Free it with `nelisp-os-buffer-free'."
  (nelisp-os--require-supported)
  (unless (integerp size)
    (signal 'wrong-type-argument (list 'integerp size)))
  (unless (and (> size 0) (<= size nelisp-os--buffer-max-size))
    (signal 'args-out-of-range (list size)))
  (let ((owner (nl-ffi-memory-allocate size)))
    (vector nelisp-os--buffer-marker owner size
            (nl-ffi-memory-address owner))))

(defun nelisp-os-buffer-free (buffer)
  "Unmap BUFFER.  Freeing a freed buffer signals `wrong-type-argument'."
  (nl-ffi-memory-release (aref (nelisp-os--live buffer) 1))
  (aset buffer 3 nil)
  t)

(defun nelisp-os-buffer-size (buffer)
  "Return the size in bytes of the live BUFFER."
  (aref (nelisp-os--live buffer) 2))

(defun nelisp-os-buffer-address (buffer)
  "Return the address of the live BUFFER as an integer."
  (aref (nelisp-os--live buffer) 3))

(defmacro nelisp-os-with-buffer (spec &rest body)
  "Run BODY with a new buffer and free it on every exit.
SPEC is (VAR SIZE).  BODY may free the buffer itself."
  (declare (indent 1) (debug ((symbolp form) body)))
  (let ((var (car spec))
        (buffer (make-symbol "buffer")))
    `(let* ((,buffer (nelisp-os-buffer-make ,(cadr spec)))
            (,var ,buffer))
       (unwind-protect
           (progn ,@body)
         (when (nelisp-os-buffer-live-p ,buffer)
           (nelisp-os-buffer-free ,buffer))))))

(defun nelisp-os--at (buffer offset width)
  "Return the address of WIDTH bytes at OFFSET inside BUFFER, after checks."
  (nelisp-os--live buffer)
  (unless (integerp offset)
    (signal 'wrong-type-argument (list 'integerp offset)))
  (unless (and (>= offset 0) (<= offset (- (aref buffer 2) width)))
    (signal 'args-out-of-range (list buffer offset width)))
  (+ (nelisp-os-buffer-address buffer) offset))

(defun nelisp-os--unsigned (value limit)
  "Check that VALUE is an integer from 0 to LIMIT and return it."
  (unless (integerp value)
    (signal 'wrong-type-argument (list 'integerp value)))
  (unless (and (>= value 0) (<= value limit))
    (signal 'args-out-of-range (list value 0 limit)))
  value)

;; 16 and 64 bit accesses are built from narrower ones: there is no 16 bit
;; primitive, and `ptr-read-u64' / `ptr-write-u64' do not carry values which
;; are bignums (2^61 and above) or have bit 63 set.

(defun nelisp-os-buffer-get-u8 (buffer offset)
  "Return the byte of BUFFER at OFFSET."
  (ptr-read-u8 (nelisp-os--at buffer offset 1) 0))

(defun nelisp-os-buffer-get-u16 (buffer offset)
  "Return the little-endian 16 bit number of BUFFER at OFFSET."
  (let ((address (nelisp-os--at buffer offset 2)))
    (+ (ptr-read-u8 address 0) (ash (ptr-read-u8 address 1) 8))))

(defun nelisp-os-buffer-get-u32 (buffer offset)
  "Return the little-endian 32 bit number of BUFFER at OFFSET."
  (ptr-read-u32 (nelisp-os--at buffer offset 4) 0))

(defun nelisp-os-buffer-get-u64 (buffer offset)
  "Return the little-endian unsigned 64 bit number of BUFFER at OFFSET."
  (let ((address (nelisp-os--at buffer offset 8)))
    (+ (ptr-read-u32 address 0) (ash (ptr-read-u32 address 4) 32))))

(defun nelisp-os-buffer-set-u8 (buffer offset value)
  "Store the byte VALUE in BUFFER at OFFSET and return VALUE."
  (let ((address (nelisp-os--at buffer offset 1)))
    (ptr-write-u8 address 0 (nelisp-os--unsigned value #xff))
    value))

(defun nelisp-os-buffer-set-u16 (buffer offset value)
  "Store the 16 bit VALUE in BUFFER at OFFSET and return VALUE."
  (let ((address (nelisp-os--at buffer offset 2)))
    (nelisp-os--unsigned value #xffff)
    (ptr-write-u8 address 0 (logand value #xff))
    (ptr-write-u8 address 1 (ash value -8))
    value))

(defun nelisp-os-buffer-set-u32 (buffer offset value)
  "Store the 32 bit VALUE in BUFFER at OFFSET and return VALUE."
  (let ((address (nelisp-os--at buffer offset 4)))
    (ptr-write-u32 address 0 (nelisp-os--unsigned value #xffffffff))
    value))

(defun nelisp-os-buffer-set-u64 (buffer offset value)
  "Store the unsigned 64 bit VALUE in BUFFER at OFFSET and return VALUE."
  (let ((address (nelisp-os--at buffer offset 8)))
    (nelisp-os--unsigned value #xffffffffffffffff)
    (ptr-write-u32 address 0 (logand value #xffffffff))
    (ptr-write-u32 address 4 (ash value -32))
    value))

(defun nelisp-os-buffer-set-pointer (buffer offset target &optional target-offset)
  "Store in BUFFER at OFFSET the address of TARGET plus TARGET-OFFSET.
TARGET is a live buffer.  TARGET-OFFSET defaults to 0 and may be at most
the size of TARGET.  Return the address stored.  Nothing keeps TARGET
alive: do not free it while the kernel can still follow the pointer."
  (let ((size (nelisp-os-buffer-size target))
        (inner (or target-offset 0)))
    (nelisp-os--unsigned inner size)
    (nelisp-os-buffer-set-u64 buffer offset
                              (+ (nelisp-os-buffer-address target) inner))))

(defun nelisp-os-buffer-copy-in (buffer offset string)
  "Copy the bytes of the unibyte STRING into BUFFER at OFFSET.
Return the number of bytes."
  (unless (and (stringp string) (not (multibyte-string-p string)))
    (signal 'wrong-type-argument (list 'unibyte-string-p string)))
  (let* ((length (length string))
         (address (nelisp-os--at buffer offset length))
         (i 0))
    (while (< i length)
      (ptr-write-u8 address i (aref string i))
      (setq i (1+ i)))
    length))

(defun nelisp-os-buffer-copy-out (buffer offset length)
  "Return LENGTH bytes of BUFFER from OFFSET as a unibyte string."
  (unless (integerp length)
    (signal 'wrong-type-argument (list 'integerp length)))
  (unless (>= length 0)
    (signal 'args-out-of-range (list buffer offset length)))
  (let ((address (nelisp-os--at buffer offset length))
        (chunks nil)
        (i 0))
    (while (< i length)
      (let ((end (min length (+ i 1024)))
            (bytes nil))
        (while (< i end)
          (push (ptr-read-u8 address i) bytes)
          (setq i (1+ i)))
        (push (apply #'unibyte-string (nreverse bytes)) chunks)))
    (if chunks
        (apply #'concat (nreverse chunks))
      (unibyte-string))))

;;; ioctl

(defun nelisp-os-ioctl (fd request buffer)
  "Call ioctl(2) on FD with REQUEST and BUFFER.
Return the result, which is 0 or greater, or the negated errno.
REQUEST is an unsigned 32 bit number.  BUFFER is a live buffer, whose
address is passed and which the kernel reads and writes in place; or nil
for a null pointer; or a fixnum passed as the argument itself, for the
requests which take a number.  The kernel trusts REQUEST for the size of
the structure: the caller must make BUFFER large enough.  The call is not
restarted after -EINTR."
  (nelisp-os--require-supported)
  (unless (integerp fd)
    (signal 'wrong-type-argument (list 'integerp fd)))
  (unless (and (>= fd -2147483648) (<= fd 2147483647))
    (signal 'args-out-of-range (list fd)))
  (nelisp-os--unsigned request #xffffffff)
  (let ((argument
         (cond
          ((null buffer) 0)
          ((nelisp-os-buffer-p buffer) (nelisp-os-buffer-address buffer))
          ((integerp buffer)
           (unless (and (>= buffer most-negative-fixnum)
                        (<= buffer most-positive-fixnum))
             (signal 'args-out-of-range (list buffer)))
           buffer)
          (t (signal 'wrong-type-argument
                     (list 'nelisp-os-buffer-live-p buffer))))))
    (syscall-direct nelisp-os--sys-ioctl fd request argument 0 0 0)))

(provide 'nelisp-os-ioctl)

;;; nelisp-os-ioctl.el ends here
