;;; nelisp-os-ioctl-standalone-smoke.el --- ioctl and buffer tests -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Run from the repository root through nelisp-os-ioctl-standalone-smoke.sh.
;; No device is opened: pipes, a socket, a temporary regular file and, where
;; the kernel allows it, userfaultfd.  The system call numbers below are those
;; of Linux x86-64.

;;; Code:

(eval-and-compile
  (add-to-list
   'load-path
   (expand-file-name
    "../src" (file-name-directory
              (or load-file-name
                  (and (boundp 'byte-compile-current-file)
                       byte-compile-current-file)
                  "packages/nl-ffi/test/x"))))
  (require 'nelisp-os-ioctl))
(declare-function syscall-direct "ext:nelisp" (nr a b c d e f))

(defvar nelisp-os-test--all nil)
(defvar nelisp-os-test--skips nil)

(defmacro nelisp-os-test (name &rest body)
  (declare (indent 1))
  `(push (cons ',name (lambda () ,@body)) nelisp-os-test--all))

(defmacro nelisp-os-should (form)
  `(unless ,form (error "failed: %S" ',form)))

(defmacro nelisp-os-should-signal (condition form)
  `(nelisp-os-should
    (eq ',condition (condition-case e (progn ,form 'no-signal)
                      (error (car e))))))

(defun nelisp-os-test--sys (nr &optional a b c)
  (syscall-direct nr (or a 0) (or b 0) (or c 0) 0 0 0))

(defmacro nelisp-os-test--with-pipe (vars &rest body)
  (declare (indent 1))
  `(nelisp-os-with-buffer (fds 8)
     (nelisp-os-should
      (= 0 (nelisp-os-test--sys 22 (nelisp-os-buffer-address fds))))
     (let ((,(car vars) (nelisp-os-buffer-get-u32 fds 0))
           (,(cadr vars) (nelisp-os-buffer-get-u32 fds 4)))
       (unwind-protect (progn ,@body)
         (nelisp-os-test--sys 3 ,(car vars))
         (nelisp-os-test--sys 3 ,(cadr vars))))))

(defun nelisp-os-test--write (fd string)
  (nelisp-os-with-buffer (b (length string))
    (nelisp-os-buffer-copy-in b 0 string)
    (nelisp-os-test--sys 1 fd (nelisp-os-buffer-address b) (length string))))

(nelisp-os-test fionread-five
  (nelisp-os-test--with-pipe (r w)
    (nelisp-os-should (= 5 (nelisp-os-test--write w "hello")))
    (nelisp-os-with-buffer (n 4)
      (nelisp-os-should (= 0 (nelisp-os-ioctl r #x541B n)))
      (nelisp-os-should (= 5 (nelisp-os-buffer-get-u32 n 0))))))

(nelisp-os-test errno
  (nelisp-os-with-buffer (b 64)
    (nelisp-os-should (= -9 (nelisp-os-ioctl -1 #x541B b)))
    (nelisp-os-should (= -9 (nelisp-os-ioctl 12345 #x541B b)))
    ;; TCGETS on a regular file: ENOTTY.
    (let ((path "target/nelisp-os-ioctl-smoke.tmp"))
      (nelisp-os-buffer-copy-in b 0 (concat path "\0"))
      (let ((fd (nelisp-os-test--sys 2 (nelisp-os-buffer-address b) #x242 384)))
        (nelisp-os-should (>= fd 0))
        (unwind-protect
            (nelisp-os-with-buffer (out 64)
              (nelisp-os-should (= -25 (nelisp-os-ioctl fd #x5401 out))))
          (nelisp-os-test--sys 3 fd)
          (nelisp-os-test--sys 87 (nelisp-os-buffer-address b)))))
    ;; A null pointer reaches the kernel: EFAULT.
    (nelisp-os-test--with-pipe (r w)
      (nelisp-os-test--write w "x")
      (nelisp-os-should (= -14 (nelisp-os-ioctl r #x541B nil))))))

(nelisp-os-test request-above-2^31
  ;; UFFDIO_API is #xc018aa3f and succeeds only with exactly that number.
  (let ((fd (nelisp-os-test--sys 323 #x80001)))
    (if (< fd 0)
        (push (list 'userfaultfd fd) nelisp-os-test--skips)
      (unwind-protect
          (nelisp-os-with-buffer (api 24)
            (nelisp-os-buffer-set-u64 api 0 #xaa)
            (nelisp-os-should (= 0 (nelisp-os-ioctl fd #xc018aa3f api)))
            (nelisp-os-should (/= 0 (nelisp-os-buffer-get-u64 api 16))))
        (nelisp-os-test--sys 3 fd))))
  ;; Seen by strace in the shell script.
  (nelisp-os-should (= -9 (nelisp-os-ioctl -1 #xdeadbeef nil)))
  (nelisp-os-should-signal args-out-of-range (nelisp-os-ioctl 0 #x100000000 nil))
  (nelisp-os-should-signal args-out-of-range (nelisp-os-ioctl 0 -1 nil))
  (nelisp-os-should-signal wrong-type-argument (nelisp-os-ioctl 0 1.0 nil))
  (nelisp-os-should-signal wrong-type-argument (nelisp-os-ioctl "0" 1 nil))
  (nelisp-os-should-signal wrong-type-argument (nelisp-os-ioctl 0 1 "x"))
  (nelisp-os-should-signal args-out-of-range (nelisp-os-ioctl 0 1 (ash 1 62))))

(nelisp-os-test widths-and-bounds
  (nelisp-os-with-buffer (b 32)
    (nelisp-os-should (= 32 (nelisp-os-buffer-size b)))
    (let ((i 0))
      (while (< i 32)
        (nelisp-os-should (= 0 (nelisp-os-buffer-get-u8 b i)))
        (setq i (1+ i))))
    (dolist (spec (list (list 1 #'nelisp-os-buffer-get-u8
                              #'nelisp-os-buffer-set-u8 #xfe)
                        (list 2 #'nelisp-os-buffer-get-u16
                              #'nelisp-os-buffer-set-u16 #xfedc)
                        (list 4 #'nelisp-os-buffer-get-u32
                              #'nelisp-os-buffer-set-u32 #xfedcba98)
                        (list 8 #'nelisp-os-buffer-get-u64
                              #'nelisp-os-buffer-set-u64 #xfedcba9876543210)))
      (let ((w (nth 0 spec)) (get (nth 1 spec)) (set (nth 2 spec))
            (v (nth 3 spec)))
        (dolist (at (list 0 (- 32 w)))
          (funcall set b at v)
          (nelisp-os-should (= v (funcall get b at))))
        (dolist (at (list -1 (- 33 w) 32 (ash 1 64)))
          (nelisp-os-should-signal args-out-of-range (funcall get b at))
          (nelisp-os-should-signal args-out-of-range (funcall set b at 0)))
        (nelisp-os-should-signal args-out-of-range (funcall set b 0 -1))
        (nelisp-os-should-signal args-out-of-range
                                 (funcall set b 0 (ash 1 (* 8 w))))
        (nelisp-os-should-signal wrong-type-argument (funcall set b 0 1.5))
        (nelisp-os-should-signal wrong-type-argument (funcall get b 1.0))))
    ;; Little-endian order.
    (nelisp-os-buffer-set-u32 b 8 #x04030201)
    (nelisp-os-should (equal (unibyte-string 1 2 3 4)
                             (nelisp-os-buffer-copy-out b 8 4))))
  (nelisp-os-with-buffer (small 4)
    (nelisp-os-should-signal args-out-of-range (nelisp-os-buffer-get-u64 small 0))))

(nelisp-os-test u64-patterns
  (nelisp-os-with-buffer (b 24)
    (dolist (v (list 0 1 (1- (ash 1 61)) (ash 1 61) (ash 1 62) (1- (ash 1 63))
                     (ash 1 63) (1- (ash 1 64)) #x8000000180000001))
      (nelisp-os-buffer-set-u64 b 16 #x5555555555555555)
      (nelisp-os-buffer-set-u64 b 8 v)
      (nelisp-os-should (= v (nelisp-os-buffer-get-u64 b 8)))
      (nelisp-os-should (= (logand v #xffffffff) (nelisp-os-buffer-get-u32 b 8)))
      (nelisp-os-should (= (ash v -32) (nelisp-os-buffer-get-u32 b 12)))
      (nelisp-os-should (= 0 (nelisp-os-buffer-get-u64 b 0)))
      (nelisp-os-should (= #x5555555555555555 (nelisp-os-buffer-get-u64 b 16))))
    (dolist (bad (list -1 (ash 1 64) (- (ash 1 63))))
      (nelisp-os-should-signal args-out-of-range
                               (nelisp-os-buffer-set-u64 b 0 bad)))))

(nelisp-os-test strings
  (nelisp-os-with-buffer (b 3000)
    (let ((s (apply #'concat
                    (make-list 10 (apply #'unibyte-string
                                         (number-sequence 0 255))))))
      (nelisp-os-should (= 2560 (nelisp-os-buffer-copy-in b 440 s)))
      (let ((out (nelisp-os-buffer-copy-out b 440 2560)))
        (nelisp-os-should (not (multibyte-string-p out)))
        (nelisp-os-should (equal s out)))
      (nelisp-os-should (equal "" (nelisp-os-buffer-copy-out b 3000 0)))
      (nelisp-os-should-signal args-out-of-range
                               (nelisp-os-buffer-copy-in b 441 s))
      (nelisp-os-should-signal args-out-of-range
                               (nelisp-os-buffer-copy-out b 2999 2))
      (nelisp-os-should-signal args-out-of-range
                               (nelisp-os-buffer-copy-out b 0 -1))
      (nelisp-os-should-signal wrong-type-argument
                               (nelisp-os-buffer-copy-in b 0 "é")))))

(nelisp-os-test lifetime
  (let ((b (nelisp-os-buffer-make 16)) kept)
    (nelisp-os-should (nelisp-os-buffer-live-p b))
    (nelisp-os-should (nelisp-os-buffer-free b))
    (nelisp-os-should (not (nelisp-os-buffer-live-p b)))
    (dolist (f (list (lambda () (nelisp-os-buffer-free b))
                     (lambda () (nelisp-os-buffer-get-u8 b 0))
                     (lambda () (nelisp-os-buffer-set-u64 b 0 1))
                     (lambda () (nelisp-os-buffer-address b))
                     (lambda () (nelisp-os-buffer-size b))
                     (lambda () (nelisp-os-buffer-copy-out b 0 1))
                     (lambda () (nelisp-os-ioctl 0 1 b))))
      (nelisp-os-should-signal wrong-type-argument (funcall f)))
    (nelisp-os-should-signal wrong-type-argument (nelisp-os-buffer-get-u8 [1] 0))
    (nelisp-os-should-signal wrong-type-argument (nelisp-os-buffer-make 1.0))
    (nelisp-os-should-signal args-out-of-range (nelisp-os-buffer-make 0))
    (catch 'out (nelisp-os-with-buffer (x 8) (setq kept x) (throw 'out nil)))
    (nelisp-os-should (not (nelisp-os-buffer-live-p kept)))
    (condition-case nil
        (nelisp-os-with-buffer (x 8) (setq kept x) (error "boom"))
      (error nil))
    (nelisp-os-should (not (nelisp-os-buffer-live-p kept)))
    ;; Freed inside the body: no second free.
    (nelisp-os-should (= 1 (nelisp-os-with-buffer (x 8)
                             (nelisp-os-buffer-free x) 1)))))

(nelisp-os-test pointer
  (nelisp-os-with-buffer (iov 16)
    (nelisp-os-with-buffer (data 16)
      (nelisp-os-should (= (nelisp-os-buffer-address data)
                           (nelisp-os-buffer-set-pointer iov 0 data)))
      (nelisp-os-should (= (nelisp-os-buffer-address data)
                           (nelisp-os-buffer-get-u64 iov 0)))
      (nelisp-os-buffer-set-pointer iov 0 data 3)
      (nelisp-os-should (= (+ 3 (nelisp-os-buffer-address data))
                           (nelisp-os-buffer-get-u64 iov 0)))
      (nelisp-os-should-signal args-out-of-range
                               (nelisp-os-buffer-set-pointer iov 0 data 17))
      (nelisp-os-should-signal args-out-of-range
                               (nelisp-os-buffer-set-pointer iov 9 data))
      ;; writev and readv follow the pointer.
      (nelisp-os-buffer-copy-in data 3 "through")
      (nelisp-os-buffer-set-u64 iov 8 7)
      (nelisp-os-test--with-pipe (r w)
        (nelisp-os-should
         (= 7 (nelisp-os-test--sys 20 w (nelisp-os-buffer-address iov) 1)))
        (nelisp-os-buffer-set-pointer iov 0 data 9)
        (nelisp-os-should
         (= 7 (nelisp-os-test--sys 19 r (nelisp-os-buffer-address iov) 1)))
        (nelisp-os-should (equal "through"
                                 (nelisp-os-buffer-copy-out data 9 7)))))))

(nelisp-os-test ioctl-with-inner-pointer
  ;; SIOCGIFCONF: struct ifconf { int len; void *buf; }, both directions.
  (let ((s (nelisp-os-test--sys 41 2 2 0)))
    (nelisp-os-should (>= s 0))
    (unwind-protect
        (nelisp-os-with-buffer (conf 16)
          (nelisp-os-with-buffer (list 4000)
            (nelisp-os-buffer-set-u32 conf 0 4000)
            (nelisp-os-buffer-set-pointer conf 8 list)
            (nelisp-os-should (= 0 (nelisp-os-ioctl s #x8912 conf)))
            (nelisp-os-should (> (nelisp-os-buffer-get-u32 conf 0) 0))
            (nelisp-os-should (/= 0 (nelisp-os-buffer-get-u8 list 0)))))
      (nelisp-os-test--sys 3 s))))

(nelisp-os-test garbage-collection
  (nelisp-os-test--with-pipe (r w)
    (nelisp-os-test--write w "hello")
    (nelisp-os-with-buffer (n 4096)
      (nelisp-os-buffer-set-u64 n 8 (1- (ash 1 64)))
      (let ((address (nelisp-os-buffer-address n)) (keep nil) (i 0))
        (while (< i 30)
          (setq keep (make-list 2000 (make-string 40 ?x)))
          (garbage-collect)
          (setq i (1+ i)))
        (nelisp-os-should (= 2000 (length keep)))
        (nelisp-os-should (= address (nelisp-os-buffer-address n)))
        (nelisp-os-should (= (1- (ash 1 64)) (nelisp-os-buffer-get-u64 n 8)))
        (nelisp-os-should (= 0 (nelisp-os-ioctl r #x541B n)))
        (nelisp-os-should (= 5 (nelisp-os-buffer-get-u32 n 0)))))))

;; Negative controls: the shell script names a file which breaks one of the
;; functions under test; the run must then fail.
(let ((file (getenv "NELISP_OS_IOCTL_SABOTAGE")))
  (when (and file (not (equal file "")))
    (load file nil t t)))

(let ((pass 0) (fail 0))
  (dolist (test (reverse nelisp-os-test--all))
    (condition-case err
        (progn (funcall (cdr test)) (setq pass (1+ pass)))
      (error (setq fail (1+ fail))
             (princ (format "FAIL %s: %S\n" (car test) err)))))
  (dolist (skip nelisp-os-test--skips)
    (princ (format "SKIP part: %S\n" skip)))
  (princ (format "NELISP-OS-IOCTL pass=%d fail=%d\n" pass fail)))

;;; nelisp-os-ioctl-standalone-smoke.el ends here
