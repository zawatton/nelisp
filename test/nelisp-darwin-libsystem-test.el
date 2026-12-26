;;; nelisp-darwin-libsystem-test.el --- The macOS system call layer against Linux  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; One native program makes many system calls and prints their results.  It is
;; compiled twice: for Linux x86-64, where the kernel answers, and for macOS
;; arm64, where nelisp-darwin-libsystem.el turns the calls into libSystem's.
;; The second one runs under qemu in test/fixtures/macho-run.c, which has the
;; behaviour of Darwin.  Both must print the same, so the Linux kernel is the
;; specification of the layer.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'nelisp-darwin-libsystem)
(require 'nelisp-standalone-build
         (expand-file-name "../scripts/nelisp-standalone-build"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))

(defconst nelisp-darwin-libsystem-test--directory
  (file-name-directory (or load-file-name buffer-file-name)))

(defvar nelisp-darwin-libsystem-test--runner nil
  "The compiled stand-in for dyld, or nil.")

(defun nelisp-darwin-libsystem-test-runner ()
  "Return the command that runs a Mach-O program; skip without the tools."
  (let ((qemu (or (executable-find "qemu-aarch64-static")
                  (executable-find "qemu-aarch64")))
        (gcc (executable-find "aarch64-linux-gnu-gcc")))
    (unless (and qemu gcc) (ert-skip "needs qemu-aarch64 and an AArch64 gcc"))
    (unless nelisp-darwin-libsystem-test--runner
      (let ((out (make-temp-file "macho-run")))
        (with-temp-buffer
          (unless (eql 0 (call-process
                          gcc nil t nil "-O1" "-static" "-pthread" "-w" "-o" out
                          (expand-file-name
                           "fixtures/macho-run.c"
                           nelisp-darwin-libsystem-test--directory)
                          "-lm")))
            (ert-fail (buffer-string))))
        (add-hook 'kill-emacs-hook (lambda () (delete-file out)))
        (setq nelisp-darwin-libsystem-test--runner out)))
    (list qemu nelisp-darwin-libsystem-test--runner)))

(defconst nelisp-darwin-libsystem-test--helpers
  '((defun t_digits (value buffer end)
      (if (< value 10)
          (seq (ptr-write-u8 buffer (- end 1) (+ 48 value)) (- end 1))
        (seq (ptr-write-u8 buffer (- end 1) (+ 48 (mod value 10)))
             (t_digits (/ value 10) buffer (- end 1)))))
    (defun t_out (label value)
      (let* ((buffer (frame-alloc 64)) (start 0))
        (seq (ptr-write-u8 buffer 40 10)
             (setq start (t_digits (if (< value 0) (- 0 value) value) buffer 40))
             (if (< value 0)
                 (seq (setq start (- start 1)) (ptr-write-u8 buffer start 45)) 0)
             (setq start (- start 1))
             (ptr-write-u8 buffer start 32)
             (setq start (t_digits label buffer start))
             (syscall-direct 1 1 (+ buffer start) (- 41 start) 0 0 0)
             value)))
    (defun t_sum (buffer count)
      (let ((i 0) (sum 0))
        (seq (while (< i count)
               (seq (setq sum (+ (* (logand sum 1048575) 31) (ptr-read-u8 buffer i)))
                    (setq i (+ i 1))))
             sum)))
    ;; Order of the entries is the file system's: a sum that ignores it.
    (defun t_names (buffer size)
      (let ((at 0) (sum 0) (n 0))
        (seq (while (< at size)
               (seq (setq n 0)
                    (while (/= (ptr-read-u8 buffer (+ at (+ 19 n))) 0)
                      (setq n (+ n 1)))
                    (setq sum (+ sum (+ (* (ptr-read-u8 buffer (+ at 18)) 1000000)
                                        (t_sum (+ buffer (+ at 19)) n))))
                    (setq at (+ at (ptr-read-u16 buffer (+ at 16))))))
             (if (= at size) sum -1))))
    (defun t_pts (name number)
      (let ((end 0) (digits (frame-alloc 32)) (start 0))
        (seq (setq start (t_digits number digits 20))
             (setq end 9)
             (while (< start 20)
               (seq (ptr-write-u8 name end (ptr-read-u8 digits start))
                    (setq end (+ end 1)) (setq start (+ start 1))))
             (ptr-write-u8 name end 0)
             name)))
    (defun t_thread (box)
      (seq (atomic-fetch-add (+ box 8) 41)
           (atomic-fetch-add box 1)
           (syscall-direct 60 0 0 0 0 0 0)))
    (defun t_spawn (box stack)
      (let* ((id (syscall-direct 56 768 (+ stack 1048576) 0 0 0 0)))
        (if (= id 0) (t_thread box)
          (if (< id 0) -1 0))))
    (defun t_wait (box count)
      (let ((time (frame-alloc 16)) (tries 0))
        (seq (ptr-write-u64 time 0 0) (ptr-write-u64 time 8 1000000)
             (while (and (< (atomic-fetch-add box 0) count) (< tries 5000))
               (seq (syscall-direct 35 time 0 0 0 0 0)
                    (setq tries (+ tries 1))))
             (atomic-fetch-add box 0)))))
  "Functions of the test program.")

(defun nelisp-darwin-libsystem-test--string (variable string)
  "Return forms that store STRING with its NUL at VARIABLE."
  `(seq ,@(cl-loop for c across (concat string "\0") for i from 0
                   collect `(ptr-write-u8 ,variable ,i ,c))))

(defconst nelisp-darwin-libsystem-test--steps
  '((files
     (95 0)                             ; umask
     (:string a "one") (:string b "two") (:string c "dir") (:string d "dir/x")
     (:set fd (2 a #x800c2 #o640))      ; O_RDWR|O_CREAT|O_EXCL|O_CLOEXEC
     (:show (< fd 0)) (:show (2 a #xc2 #o640)) (:show (72 fd 1 0))
     (:show (logand (72 fd 3 0) #xc03))
     (:show (72 fd 4 #xc00)) (:show (logand (72 fd 3 0) #xc03)) (:show (72 fd 4 0))
     (:show (1 fd a 4)) (:show (18 fd b 3 9)) (:show (8 fd 0 1)) (:show (8 fd 0 2))
     (:show (17 fd m 12 0)) (:show (:call t_sum m 12))
     (:show (5 fd s)) (:show (:u32 s 24)) (:show (:u64 s 16)) (:show (:u64 s 48))
     (:show (= (:u32 s 28) (102)))
     (:put64 m 0 1000000001) (:put64 m 8 123456789) (:put64 m 16 1500000002)
     (:put64 m 24 987654321)
     (:show (280 -100 a m 0)) (:show (4 a s)) (:show (:u64 s 72)) (:show (:u64 s 80))
     (:show (:u64 s 88)) (:show (:u64 s 96))
     (:put64 m 8 #x3ffffffe) (:put64 m 24 #x3ffffffe) (:show (280 -100 a m 0))
     (:show (6 a s)) (:show (:u64 s 88))
     (:show (262 fd e s #x1000)) (:show (:u64 s 48))
     (:show (77 fd 5)) (:show (76 a 6)) (:show (4 a s)) (:show (:u64 s 48))
     (:show (4 b s)) (:show (83 c #o755)) (:show (83 c #o755))
     (:show (257 -100 d #x41 #o600)) (:show (84 c)) (:show (87 d)) (:show (4 d s))
     (:show (2 a #x10000 0)) (:show (88 a b)) (:show (2 b #x20000 0))
     (:show (89 b m 99)) (:show (:call t_sum m 3)) (:show (89 a m 99))
     (:show (6 b s)) (:show (logand (:u32 s 24) #o170000))
     (:show (86 b d)) (:show (6 d s)) (:show (logand (:u32 s 24) #o170000))
     (:show (21 a 4)) (:show (439 -100 d 0 #x100)) (:show (21 e 0))
     (:show (90 a #o400)) (:show (268 -100 a #o444)) (:show (4 a s)) (:show (:u32 s 24))
     (:show (263 -100 c 0)) (:show (263 -100 d 0)) (:show (263 -100 c #x200))
     (:show (82 a c)) (:show (316 -100 c -100 b 1)) (:show (316 -100 c -100 b 2))
     (:show (6 c s)) (:show (logand (:u32 s 24) #o170000))
     (:string b "/proc/self/cwd") (:show (89 b m 200)) (:show (:call t_sum m 5))
     (:show (33 fd 57 0)) (:string b "/proc/self/fd/57")
     (:show (89 b m 200)) (:show (:call t_sum m 8)) (:show (3 57))
     (:show (89 b m 200))
     ;; A reservation, then a piece of it that is no whole 16 KiB page.
     (:set k (9 0 #x40000 0 #x22 -1 0)) (:show (< k 0))
     (:show (= (9 (+ k #x4000) #x10000 3 #x32 -1 0) (+ k #x4000)))
     (:show (= (9 (+ k #x14000) #x7000 3 #x32 -1 0) (+ k #x14000)))
     (:put64 k #x1a000 77) (:show (:u64 k #x1a000)) (:show (11 k #x40000))
     (:show (75 fd)) (:show (74 fd)) (:show (3 fd)) (:show (3 fd)))
    (directories
     (:string a ".") (:string b "x1") (:string c "a longer name") (:string d "sub")
     (3 (2 b #x41 #o600)) (3 (2 c #x41 #o600)) (83 d #o700)
     (:show (79 m 4000 ) :positive) (:show (:u8 m 0)) (:show (79 m 1))
     (:set fd (2 a #x90000 0)) (:show (217 fd m 8))
     (:set n (217 fd m 4000)) (:show (:call t_names m n)) (:show (217 fd m 4000))
     (:show (8 fd 0 0)) (:set n (217 fd m 48)) (:show (> n 0))
     (:set k (217 fd m 4000)) (:show (> k 0)) (:show (217 fd m 4000)) (:show (3 fd))
     (:show (3 fd)) (:set fd (2 b 0 0)) (:show (217 fd m 100)) (:show (3 fd))
     (:show (80 d)) (:show (80 e)) (:show (81 0)))
    (descriptors
     (:show (293 m #x80800)) (:set fd (:u32 m 0)) (:set n (:u32 m 4))
     (:show (72 fd 1 0)) (:show (logand (72 fd 3 0) #x803))
     (:show (0 fd s 5)) (:show (1 n m 8)) (:show (16 fd #x541b s)) (:show (:u32 s 0))
     (:put32 p 0 fd) (:put32 p 4 1) (:show (7 p 1 0)) (:show (:u16 p 6))
     (:put64 q 0 0) (:put64 q 8 1000000) (:show (271 p 1 q 0)) (:show (0 fd s 5))
     (:show (0 fd s 5)) (:show (7 p 1 10)) (:show (:u16 p 6))
     (:show (292 fd fd 0)) (:show (292 fd 77 #x80000)) (:show (72 77 1 0))
     (:show (33 fd 78)) (:show (72 78 1 0)) (:show (72 fd 0 90)) (:show (72 fd 1030 91))
     (:show (72 91 1 0)) (:show (72 fd 9999 0))
     (:show (3 n)) (:show (7 p 1 10)) (:show (:u16 p 6)) (:show (0 fd s 5))
     (:put32 p 0 95) (:show (7 p 1 0)) (:show (:u16 p 6)) (:show (3 95))
     (:show (16 fd #x5401 s)) (:show (16 77 #x5999 s)))
    (locks
     (:string a "lock") (:set fd (2 a #x42 #o600))
     (:put64 p 0 1) (:put64 p 8 10) (:put64 p 16 5) (:put64 p 24 0)
     (:show (72 fd 6 p))
     (:child (:show (72 fd 6 p)) (:show (72 fd 5 p)) (:show (:u16 p 0))
             (:show (:u64 p 8)) (:show (:u64 p 16)) (:show (= (:u32 p 24) (110)))
             (:put64 p 8 20) (:show (72 fd 6 p)))
     (:put64 p 0 2) (:put64 p 8 0) (:put64 p 16 0) (:show (72 fd 5 p))
     (:show (:u16 p 0)) (:show (73 fd 6)) (:show (73 fd 8)))
    (processes
     (:child (:quit 7)) (:child (62 (39) 9)) (:child (62 (39) 15))
     (:show (61 -1 m 0 0)) (:show (61 -1 m 1 0)) (:show (62 999999999 0))
     (:show (= (39) (110))) (:show (= (102) (107))) (:show (= (104) (108)))
     (:show (= (111) (121 0))) (:show (< 0 (186))) (:show (98 0 s))
     (:show (< (:u64 s 8) 1000000)) (:show (< (:u64 s 24) 1000000))
     (:show (302 0 7 0 q)) (:put64 q 0 200) (:show (302 0 7 q 0)) (:show (97 7 q))
     (:show (:u64 q 0)) (:show (97 9 q)) (:show (:u64 q 0)) (:show (160 9 q))
     (:show (140 0 0)) (:show (141 0 0 3)) (:show (140 0 0))
     (:string a "/bin/none") (:put64 m 0 0) (:show (59 a m m)))
    (signals
     (:put64 s 0 1) (:put64 s 8 #x90000000) (:put64 s 24 #x4001)
     (:show (13 15 s 0 8)) (:show (13 15 0 q 8)) (:show (:u64 q 0))
     (:show (logand (:u64 q 8) #xf0000007)) (:show (:u64 q 24)) (:show (62 (39) 15))
     (:show (13 9 s 0 8))
     (:put64 s 0 0) (:put64 s 8 0) (:show (13 15 s q 8)) (:show (:u64 q 0))
     (:put64 s 0 #x4000) (:show (14 0 s 0 8)) (:show (14 0 0 q 8)) (:show (:u64 q 0))
     (:show (62 (39) 15)) (:show (127 q 8)) (:show (:u64 q 0))
     (:show (234 (39) (186) 0)))
    (time
     (:show (228 0 q)) (:set n (:u64 q 0)) (:show (96 q 0)) (:show (< (- (:u64 q 0) n) 3))
     (:show (< (:u64 q 8) 1000000)) (:show (< (- (201 0) n) 3))
     (:show (228 1 q)) (:set n (+ (* (:u64 q 0) 1000000000) (:u64 q 8)))
     (:put64 q 0 0) (:put64 q 8 3000000) (:show (35 q 0)) (:show (228 1 q))
     (:show (> (- (+ (* (:u64 q 0) 1000000000) (:u64 q 8)) n) 2999999))
     (:put64 q 8 (+ (:u64 q 8) 1000000)) (:show (230 1 1 q 0))
     (:show (230 1 1 q 0)) (:show (228 2 q)) (:show (:u64 q 0)) (:show (228 99 q))
     (:show (229 1 q)) (:show (:u64 q 0)))
    (memory
     (:string a "pages") (:set fd (2 a #x42 #o600)) (77 fd 40000)
     (:show (18 fd a 5 4096)) (:show (18 fd a 5 20480)) (:show (18 fd a 4 39990))
     (:set n (9 0 100000 3 34 -1 0)) (:show (> n 4095)) (:show (:u64 n 99992))
     (:put64 n 0 77) (:put64 n 4096 78) (:put64 n 8192 79)
     (:set k (9 0 5000 1 2 fd 4096)) (:show (:call t_sum k 5)) (:show (11 k 5000))
     (:show (= (9 (+ n 4096) 4096 3 18 fd 4096) (+ n 4096))) (:show (:u64 n 0))
     (:show (:call t_sum (+ n 4096) 10)) (:show (:u64 n 8192))
     (:show (= (9 (+ n 4096) 4096 3 50 -1 0) (+ n 4096))) (:show (:u64 n 4096))
     (:show (= (9 n 65536 3 18 fd 0) n)) (:show (:call t_sum (+ n 20480) 5))
     (:put64 n 16384 5) (:show (0 fd m 8)) (:show (:u64 m 0))
     (:show (10 n 16384 1)) (:show (17 fd n 8 0)) (:show (10 n 16384 3))
     (:show (17 fd n 8 0)) (:show (11 n 100000))
     (:show (9 0 0 3 34 -1 0)) (:show (9 0 4096 3 2 -1 0))
     (:set n (9 0 40000 3 1 fd 0)) (:put64 n 0 #x41424344) (:show (17 fd m 8 0))
     (:show (:u64 m 0)) (:show (11 n 40000)) (:show (318 m 16 0))
     (:show (/= (:u64 m 0) #x41424344)))
    (sockets
     (:show (:set fd (41 2 #x80801 0)) :positive) (:show (72 fd 1 0))
     (:show (logand (72 fd 3 0) #x802)) (:put32 m 0 1) (:show (54 fd 1 2 m 4))
     (:put64 a 0 0) (:put64 a 8 0) (:put8 a 0 2) (:put8 a 4 127) (:put8 a 7 1)
     (:show (49 fd a 16)) (:show (50 fd 5)) (:put32 q 0 100) (:show (51 fd b q))
     (:show (:u32 q 0)) (:show (:u16 b 0)) (:show (:u32 b 4)) (:show (/= (:u16 b 2) 0))
     (:show (43 fd s q)) (:show (:set n (41 2 1 0)) :positive) (:show (42 n b 16))
     (:put32 p 0 fd) (:put32 p 4 1) (:show (7 p 1 1000)) (:put32 q 0 100)
     (:show (:set k (288 fd s q #x80000)) :positive) (:show (:u32 q 0))
     (:show (:u16 s 0)) (:show (72 k 1 0)) (:show (logand (72 k 3 0) #x802))
     (:show (1 n a 5)) (:show (45 k m 100 2 0 0)) (:show (45 k m 100 0 0 0))
     (:show (45 k m 100 #x40 0 0)) (:show (44 k a 3 0 0 0)) (:show (0 n m 100))
     (:show (54 n 6 1 a 4)) (:put32 q 0 4) (:show (55 n 1 3 m q)) (:show (:u32 m 0))
     (:show (55 n 1 9999 m q)) (:show (48 k 1)) (:show (0 n m 9)) (:show (3 k)) (:show (3 fd)) (:show (3 n))
     (:set n (41 2 1 0)) (:show (42 n b 16)) (3 n)
     (:set n (41 2 #x801 0)) (:show (42 n b 16)) (:put32 p 0 n) (:put32 p 4 4)
     (:show (7 p 1 1000)) (:put32 q 0 4) (:show (55 n 1 4 m q)) (:show (:u32 m 0))
     (3 n) (:show (41 77 1 0)) (:show (52 0 m q))
     (:put64 a 0 0) (:put64 a 8 0) (:put64 a 16 0) (:put64 a 24 0) (:put8 a 0 10)
     (:put8 a 23 1) (:set n (41 10 2 0)) (:put32 m 0 1) (:show (54 n 41 26 m 4))
     (:show (49 n a 28)) (:put32 q 0 100) (:show (51 n b q)) (:show (:u16 b 0))
     (:show (:u8 b 23)) (:show (:u32 q 0)) (:show (44 n a 5 0 b 28))
     (:put32 q 0 100) (:show (45 n m 50 0 s q)) (:show (:u16 s 0)) (3 n)
     (:string b "xsock") (:put16 a 0 1) (:call t_copy (+ a 2) b 6)
     (:set fd (41 1 1 0)) (:show (49 fd a 8)) (:show (50 fd 1)) (:set n (41 1 1 0))
     (:show (42 n a 8)) (:show (4 b s)) (:show (logand (:u32 s 24) #o170000))
     (:show (53 1 #x80801 0 m)) (:show (72 (:u32 m 4) 1 0))
     (:show (1 (:u32 m 0) a 3)) (:show (0 (:u32 m 4) s 9)))
    (terminal
     (:string a "/dev/ptmx") (:set fd (2 a #x102 0)) (:show (> fd 2))
     (:put32 m 0 0) (:show (16 fd #x40045431 m)) (:show (16 fd #x80045430 m))
     (:string b "/dev/pts/") (:call t_pts b (:u32 m 0))
     (:set n (2 b #x102 0)) (:show (> n 2)) (:show (16 n #x5401 s))
     (:show (:u32 s 0)) (:show (:u32 s 4)) (:show (logand (:u32 s 8) #xfff))
     (:show (:u32 s 12)) (:show (:call t_sum (+ s 17) 7))
     (:show (:call t_sum (+ s 25) 7))
     (:put32 s 0 #x1400) (:put32 s 4 #x1805) (:put32 s 12 #x8a31) (:put8 s 17 7)
     (:put8 s 20 0) (:put8 s 22 9) (:put8 s 23 0) (:show (16 n #x5404 s))
     (:show (16 n #x5401 m)) (:show (:u32 m 0)) (:show (:u32 m 4))
     (:show (logand (:u32 m 8) #xfff)) (:show (:u32 m 12)) (:show (:u8 m 17))
     (:show (:u8 m 20)) (:show (:u8 m 22)) (:show (:u8 m 23))
     (:put32 m 12 0) (:put32 m 4 0) (:put8 m 22 0) (:put8 m 23 1) (:show (16 n #x5402 m))
     (:put32 p 0 n) (:put32 p 4 1) (:show (7 p 1 20)) (:show (:u16 p 6))
     (:put64 m 0 #x0000000000500019) (:show (16 fd #x5414 m)) (:put64 m 0 0)
     (:show (16 n #x5413 m)) (:show (:u64 m 0)) (:show (1 fd a 5))
     (:show (7 p 1 1000)) (:show (:u16 p 6)) (:show (16 n #x541b m)) (:show (:u32 m 0))
     (:show (0 n m 50)) (:put32 p 4 5) (:show (7 p 1 -1)) (:show (:u16 p 6))
     (:show (16 n #x540b 2)) (:show (4 b s)) (:show (logand (:u32 s 24) #o170000)) (:show (21 b 6))
     (:child (:show (< 0 (112))) (:show (16 n #x540e 0)) (:show (= (111) (39)))
             (:show (16 n #x540f m)) (:show (= (:u32 m 0) (39))))
     (:show (3 n)) (:show (3 fd)))
    (names
     (:string a ".") (:string b "f") (:string c "g") (:string d "h")
     (:set fd (2 a #x10000 0)) (:show (258 fd d #o750)) (:show (258 fd d #o750))
     (:set n (2 b #x42 #o644)) (:put64 m 0 a) (:put64 m 8 1) (:put64 m 16 b)
     (:put64 m 24 2) (:show (20 n m 2)) (:show (8 n 0 0)) (:put64 m 0 s)
     (:put64 m 16 p) (:show (19 n m 2)) (:show (:u8 s 0)) (:show (:u8 p 0))
     (:show (91 n #o4711)) (:show (262 fd b s 0)) (:show (:u32 s 24))
     (:show (:u64 s 48)) (:show (92 b (102) (104))) (:show (93 n (102) (104)))
     (:show (94 b (102) (104))) (:show (260 -100 b (102) (104) #x100))
     (:show (264 fd b fd c)) (:show (266 b fd b)) (:show (267 fd b m 9))
     (:show (:u8 m 0)) (:put64 m 0 5) (:put64 m 8 7) (:put64 m 16 9) (:put64 m 24 11)
     (:show (235 c m)) (:show (4 c s)) (:show (:u64 s 72)) (:show (:u64 s 80))
     (:show (:u64 s 88)) (:show (:u64 s 96)) (:put64 m 8 13) (:put64 m 24 15)
     (:show (280 n 0 m 0)) (:show (5 n s)) (:show (:u64 s 80)) (:show (:u64 s 96))
     (:set k (32 n)) (:show (> k n)) (:show (3 k)) (:show (269 fd c 4))
     (:show (24)) (162) (:show (> (115 0 0) -1)) (:show (105 (102))) (:show (106 (104)))
     (:show (63 m)) (:show (> (:u8 m 65) 0)) (:show (161 e)) (:show (17 -1 m 1 0))
     (:string s "/proc/self/exe") (:set k (89 s m 4000)) (:show (> k 1))
     (:show (:u8 m 0)) (:put8 m k 0) (:show (21 m 1)) (:show (89 s m 3))
     (:child (:show (109 0 0)) (:show (= (121 0) (39))) (:show (= (124 0) (39))))
     (:show (124 999999999)))
    (timers
     (:put64 s 0 1) (:put64 s 8 #x4000000) (:show (13 14 s 0 8))
     (:put64 m 0 0) (:put64 m 8 0) (:put64 m 16 50) (:put64 m 24 0)
     (:show (38 0 m p)) (:show (36 0 p)) (:show (< (:u64 p 16) 51)) (:show (:u64 p 0))
     (:show (37 0)) (:show (< 0 (37 100)))
     (:child (:put64 s 0 0) (:put64 s 8 0) (13 14 s 0 8) (:put64 m 16 0)
             (:put64 m 24 20000) (:show (38 0 m 0)) (:put64 q 0 0) (130 q 8)
             (:quit 3)))
    (code
     (:set n (9 0 100000 7 34 -1 0)) (:show (> n 4095)) (:call t_code n 42)
     (:show (10 n 100000 5)) (:show (:run n)) (:show (10 n 100000 3))
     (:call t_code n 77) (:call t_code (+ n 70000) 78) (:show (10 n 100000 5))
     (:show (:run n)) (:show (:run (+ n 70000)))
     (:set k (9 0 20000 3 34 -1 0)) (:show (> k 4095)) (:call t_code k 5)
     (:show (10 k 20000 5)) (:show (:run k)) (:show (:run n))
     (:show (11 k 20000)) (:show (11 n 100000)))
    (threads
     (:put64 s 0 0) (:put64 s 8 0)
     (:set n (9 0 4194304 3 34 -1 0)) (:show (> n 4095))
     (:show (:call t_spawn s n)) (:show (:call t_spawn s (+ n 1048576)))
     (:show (:call t_spawn s (+ n 2097152)))
     (:show (:call t_wait s 3)) (:show (:u64 s 8))))
  "Named programs.  (NR ARG...) is a system call, `:show' prints a value.")

(defun nelisp-darwin-libsystem-test--expand (form)
  "Return the native form of the test step FORM."
  (pcase form
    ((pred atom) form)
    (`(,(and nr (pred integerp)) . ,args)
     (setq args (mapcar #'nelisp-darwin-libsystem-test--expand args))
     `(syscall-direct ,nr ,@args ,@(make-list (- 6 (length args)) 0)))
    (`(:string ,v ,s) (nelisp-darwin-libsystem-test--string v s))
    (`(:set ,v ,x) `(setq ,v ,(nelisp-darwin-libsystem-test--expand x)))
    (`(:show ,x :positive)
     `(t_out 0 (> ,(nelisp-darwin-libsystem-test--expand x) 0)))
    (`(:show ,x) `(t_out 0 ,(nelisp-darwin-libsystem-test--expand x)))
    (`(:quit ,x) `(syscall-direct 231 ,x 0 0 0 0 0))
    ;; Runs in a child; the parent shows its status.
    (`(:child . ,steps)
     `(let ((child (syscall-direct 57 0 0 0 0 0 0)))
        (if (= child 0)
            (seq ,@(mapcar #'nelisp-darwin-libsystem-test--expand steps)
                 (syscall-direct 231 0 0 0 0 0 0))
          (seq (t_out 0 (= (syscall-direct 61 child m 0 0 0 0) child))
               (t_out 0 (ptr-read-u32 m 0))))))
    (`(,(and op (or :u8 :u16 :u32 :u64)) ,x ,offset)
     `(,(intern (format "ptr-read-%s" (substring (symbol-name op) 1)))
       ,(nelisp-darwin-libsystem-test--expand x) ,offset))
    (`(,(and op (or :put8 :put16 :put32 :put64)) ,x ,offset ,value)
     `(,(intern (format "ptr-write-u%s" (substring (symbol-name op) 4)))
       ,x ,offset ,(nelisp-darwin-libsystem-test--expand value)))
    (`(:run ,x)
     `(extern-call-ptr ,(nelisp-darwin-libsystem-test--expand x)))
    (`(:call ,f . ,args)
     (cons f (mapcar #'nelisp-darwin-libsystem-test--expand args)))
    (_ (cons (car form)
             (mapcar #'nelisp-darwin-libsystem-test--expand (cdr form))))))

(defun nelisp-darwin-libsystem-test--number (form)
  "Replace the label 0 of each `t_out' in FORM by a running number."
  (let ((n 0))
    (cl-labels ((walk (x)
                  (when (consp x)
                    (when (and (eq (car x) 't_out) (eql 0 (cadr x)))
                      (setcar (cdr x) (cl-incf n)))
                    (while (consp x) (walk (pop x))))))
      (walk form))
    form))

(defun nelisp-darwin-libsystem-test--source (steps arm)
  "Return the native source of a program that runs STEPS.
Its scratch blocks A, B, C and D hold 128 bytes, P, S and Q 256, M 4096; E is an
empty string.  ARM is non-nil for the arm64 program."
  `(seq
    ;; At P a function that returns the number N.
    (defun t_code (p n)
      ,(if arm
           '(seq (ptr-write-u32 p 0 (+ 1384120320 (* n 32))) ; mov w0, #n
                 (ptr-write-u32 p 4 3596551104))             ; ret
         '(seq (ptr-write-u8 p 0 184) (ptr-write-u32 p 1 n) ; mov eax, n
               (ptr-write-u8 p 5 195))))                    ; ret
    ,@nelisp-darwin-libsystem-test--helpers
    (defun t_copy (to from count)
      (let ((i 0))
        (seq (while (< i count)
               (seq (ptr-write-u8 to i (ptr-read-u8 from i)) (setq i (+ i 1))))
             0)))
    (defun driver (_sp)
      (let* ((a (frame-alloc 128)) (b (frame-alloc 128)) (c (frame-alloc 128))
             (d (frame-alloc 128)) (e (frame-alloc 16)) (p (frame-alloc 256))
             (s (frame-alloc 256)) (q (frame-alloc 256)) (m (frame-alloc 4096))
             (fd 0) (n 0) (k 0))
        (seq
         (ptr-write-u64 e 0 0)
         ,@(cddr (nelisp-darwin-libsystem-test--number
                  (copy-tree
                   `(seq 0 ,@(mapcar #'nelisp-darwin-libsystem-test--expand
                                     steps)))))
         0)))))

(defun nelisp-darwin-libsystem-test--build (target source file)
  "Compile and link SOURCE for TARGET into FILE."
  (let* ((nelisp-standalone--target target)
         (inhibit-message t)
         (start (nelisp-standalone--target-start-unit t))
         (main (nelisp-standalone--compile-to-unit "test-main.o" source)))
    (if (eq target 'macos-aarch64)
        (nelisp-standalone--link-macos
         file (append (list start main)
                      (nelisp-standalone--darwin-libsystem-units)))
      (nelisp-link-units file (list start main))
      (set-file-modes file #o755))
    file))

(defun nelisp-darwin-libsystem-test--run (program &rest command)
  "Run PROGRAM, through COMMAND, in an empty directory.
Return (STATUS . OUTPUT)."
  (let* ((dir (make-temp-file "nelisp-darwin-run" t))
         (default-directory (file-name-as-directory dir))
         (all (append command (list program))))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process "timeout" nil t nil "60" all)))
            (cons status (buffer-string))))
      (delete-directory dir t))))

(defun nelisp-darwin-libsystem-test--compare (name)
  "Run the program NAME on Linux and through the layer; compare."
  (unless (and (eq system-type 'gnu/linux)
               (string-prefix-p "x86_64" system-configuration))
    (ert-skip "needs Linux x86-64"))
  (let* ((runner (nelisp-darwin-libsystem-test-runner))
         (dir (make-temp-file "nelisp-darwin" t))
         (steps (cdr (assq name nelisp-darwin-libsystem-test--steps))))
    (unwind-protect
        (let* ((linux (nelisp-darwin-libsystem-test--build
                       'linux-x86_64
                       (nelisp-darwin-libsystem-test--source steps nil)
                       (expand-file-name "linux" dir)))
               (macos (nelisp-darwin-libsystem-test--build
                       'macos-aarch64
                       (nelisp-darwin-libsystem-test--source steps t)
                       (expand-file-name "macos" dir)))
               (expected (nelisp-darwin-libsystem-test--run linux))
               (actual (apply #'nelisp-darwin-libsystem-test--run macos runner)))
          (should (eql 0 (car expected)))
          ;; Each result was printed once; a child has two.
          (should (= (length (split-string (cdr expected) "\n" t))
                     (1- (length (split-string (prin1-to-string steps)
                                               "(:show\\|(:chi\\|ld ")))))
          (unless (equal expected actual)
            (ert-fail (list name :linux (cdr expected) :macos actual))))
      (delete-directory dir t))))

(defmacro nelisp-darwin-libsystem-test--define (&rest names)
  "Define a comparison test for each of NAMES."
  `(progn
     ,@(mapcar (lambda (name)
                 `(ert-deftest ,(intern (format "nelisp-darwin-libsystem-%s-like-linux"
                                                name))
                      ()
                    ,(format "The %s calls answer as the Linux kernel does." name)
                    (nelisp-darwin-libsystem-test--compare ',name)))
               names)))

(nelisp-darwin-libsystem-test--define
 files directories names descriptors locks processes signals timers time memory code
 threads sockets terminal)

(ert-deftest nelisp-darwin-libsystem-rewrite-spawn-through-after-clone ()
  ;; The result of clone as an argument, so that parent and child share no
  ;; stack slot for it (c382fe799); the layer starts a thread instead.
  (should (equal (nelisp-darwin-libsystem-rewrite
                  '(nl_thread_spawn_after_clone
                    (syscall-direct 56 768 (+ stack 67108864) 0 0 0 0)
                    child-env stack))
                 '(nl_thread_spawn_after_clone
                   (nl_dl_thread_start (data-addr nl_thread_run)
                                       (ptr-read-u64 child-env 168)
                                       stack 67108864)
                   child-env stack))))

(ert-deftest nelisp-darwin-libsystem-rewrite-names-unknown-calls ()
  "Every call becomes one of the layer; an unknown number is an error."
  (should (equal (nelisp-darwin-libsystem-rewrite
                  '(seq (syscall-direct 3 fd 0 0 0 0 0)
                        (syscall-direct 3 fd (f) 0 0 0 0)
                        (syscall-direct n 1 2 3 4 5 6)))
                 '(seq (nl_sys_close fd) (nl_os_linux_syscall 3 fd (f) 0 0 0 0)
                       (nl_os_linux_syscall n 1 2 3 4 5 6))))
  (should-error (nelisp-darwin-libsystem-rewrite
                 '(syscall-direct 999 0 0 0 0 0 0)))
  (should-error (nelisp-darwin-libsystem-rewrite
                 '(syscall-direct-store-x1 2 0 0 0 0 0 0 p 0))))

(provide 'nelisp-darwin-libsystem-test)

;;; nelisp-darwin-libsystem-test.el ends here
