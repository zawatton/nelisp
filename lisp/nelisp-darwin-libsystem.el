;;; nelisp-darwin-libsystem.el --- System calls of the macOS runtime through libSystem  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton

;; This file is not part of GNU Emacs.

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Apple guarantees the C interface of libSystem and not the numbers of the
;; kernel, so a macOS binary must not enter the kernel by itself.  The runtime
;; keeps ONE system call vocabulary on every POSIX target, that of Linux
;; x86-64: numbers, flags, error numbers (as negative results) and structure
;; layouts.  This file is the native code that turns such a call into a call
;; of libSystem on macOS arm64, and the source rewrite that puts it to use:
;;
;;   (syscall-direct 3 FD 0 0 0 0 0)  ->  (nl_sys_close FD)
;;   (syscall-direct NR A B C D E F)  ->  (nl_os_linux_syscall NR A B C D E F)
;;
;; The numbers and layouts of both sides are in nelisp-darwin-abi.el, which
;; is tested against Apple's headers.
;;
;; Not in the vocabulary, because Lisp code sees them as GNU Emacs on macOS
;; does: signal numbers (SIGCHLD is 20) and signal numbers in wait statuses.
;;
;; A call without a counterpart answers -38 (ENOSYS), as an old Linux kernel
;; does: epoll, inotify, statx, pidfd_open, futex, prctl and so on.  Callers
;; already have to handle that.

;;; Code:

(require 'cl-lib)
(require 'nelisp-darwin-abi)

(defun nelisp-darwin-libsystem--d (name)
  "Return the macOS value of NAME."
  (nelisp-darwin-abi-value name))

(defun nelisp-darwin-libsystem--l (name)
  "Return the Linux value of NAME."
  (nelisp-darwin-abi-value name t))

(defun nelisp-darwin-libsystem--constants (form)
  "Return FORM with (:d NAME) and (:l NAME) made numbers.
\(:to-d VARIABLE NAME...) is VARIABLE's Linux flags NAME... as macOS flags,
and (:to-l VARIABLE NAME...) the inverse."
  (pcase form
    (`(:d ,name) (nelisp-darwin-libsystem--d name))
    (`(:l ,name) (nelisp-darwin-libsystem--l name))
    (`(,(and way (or :to-d :to-l)) ,variable . ,names)
     (let ((result 0))
       (dolist (name names result)
         (let ((from (if (eq way :to-d) (nelisp-darwin-libsystem--l name)
                       (nelisp-darwin-libsystem--d name)))
               (to (if (eq way :to-d) (nelisp-darwin-libsystem--d name)
                     (nelisp-darwin-libsystem--l name))))
           (setq result
                 `(logior ,result
                          (if (= (logand ,variable ,from) ,from)
                              ,to 0)))))))
    ((pred consp) (mapcar #'nelisp-darwin-libsystem--constants form))
    (_ form)))

(defconst nelisp-darwin-libsystem-stack-size #x20000000
  "Size of the stack that the runtime makes for itself.
The main thread of macOS gets 8 MiB, too little for deep recursion.")

(defconst nelisp-darwin-libsystem-state-size 4096
  "Size of the zeroed block `nl_dl_state'.
At 0: 64 entries of 24 bytes for open directories: descriptor + 1, DIR*,
and the struct dirent* that did not fit in the last answer.
At 1536: 64 entries of 16 bytes for MAP_JIT mappings: address, length.")

(defconst nelisp-darwin-libsystem--plain-calls
  '((0 read 3 long) (1 write 3 long) (8 nil 3) (17 pread 4 long)
    (18 pwrite 4 long) (19 readv 3 long) (20 writev 3 long)
    (23 select 5) (24 sched_yield 0) (32 dup 1) (36 getitimer 2)
    (37 alarm 1) (38 setitimer 3) (39 getpid 0) (50 listen 2)
    (48 shutdown 2) (57 fork 0) (59 execve 3) (62 kill 2) (73 flock 2)
    (74 fsync 1) (76 truncate 2) (77 ftruncate 2) (80 chdir 1)
    (81 fchdir 1) (82 rename 2) (83 mkdir 2) (84 rmdir 1) (87 unlink 1)
    (88 symlink 2) (90 chmod 2) (91 fchmod 2)
    (92 chown 3) (93 fchown 3) (94 lchown 3) (95 umask 1) (102 getuid 0)
    (104 getgid 0) (105 setuid 1) (106 setgid 1) (107 geteuid 0)
    (108 getegid 0) (109 setpgid 2) (110 getppid 0) (111 getpgrp 0)
    (112 setsid 0) (115 getgroups 2) (121 getpgid 1) (124 getsid 1)
    (141 setpriority 3) (161 chroot 1) (235 utimes 2)
    ;; macOS only, numbers above every Linux one: what Lisp reads instead
    ;; of /proc.
    (1001 sysctlbyname 5) (1002 proc_pidinfo 5) (1003 sysctl 6)
    (1004 proc_pidpath 3) (1005 proc_pid_rusage 3))
  "Rows (NUMBER C-NAME ARGUMENTS [long]) that need no translation.
The result is an int unless `long'.")

(defconst nelisp-darwin-libsystem--calls
  '((2 nl_sys_open 3) (3 nl_sys_close 1) (4 nl_sys_stat 2) (5 nl_sys_fstat 2)
    (6 nl_sys_lstat 2) (7 nl_sys_poll 3) (8 nl_sys_lseek 3) (9 nl_sys_mmap 6)
    (10 nl_sys_mprotect 3) (11 nl_sys_munmap 2) (13 nl_sys_sigaction 3)
    (14 nl_sys_sigprocmask 3) (16 nl_sys_ioctl 3) (21 nl_sys_access 2)
    (22 nl_sys_pipe 1) (33 nl_sys_dup2 2) (35 nl_sys_nanosleep 2)
    (41 nl_sys_socket 3) (42 nl_sys_connect 3) (43 nl_sys_accept 3)
    (44 nl_sys_sendto 6) (45 nl_sys_recvfrom 6) (49 nl_sys_bind 3)
    (51 nl_sys_getsockname 3) (52 nl_sys_getpeername 3)
    (53 nl_sys_socketpair 4) (54 nl_sys_setsockopt 5)
    (55 nl_sys_getsockopt 5) (58 nl_sys_fork 0) (60 nl_sys_exit 1)
    (61 nl_sys_wait4 4) (63 nl_sys_uname 1) (72 nl_sys_fcntl 3)
    (75 nl_sys_fsync 1) (79 nl_sys_getcwd 2) (85 nl_sys_creat 2)
    (86 nl_sys_link 2) (89 nl_sys_readlink 3) (96 nl_sys_gettimeofday 2) (97 nl_sys_getrlimit 2)
    (98 nl_sys_getrusage 2) (127 nl_sys_sigpending 1)
    (130 nl_sys_sigsuspend 1) (140 nl_sys_getpriority 2)
    (160 nl_sys_setrlimit 2) (162 nl_sys_sync 0) (186 nl_sys_gettid 0)
    (200 nl_sys_tkill 2) (201 nl_sys_time 1) (217 nl_sys_getdents64 3)
    (228 nl_sys_clock_gettime 2) (229 nl_sys_clock_getres 2)
    (230 nl_sys_clock_nanosleep 4) (231 nl_sys_exit 1) (234 nl_sys_tgkill 3)
    (257 nl_sys_openat 4) (258 nl_sys_mkdirat 3) (260 nl_sys_fchownat 5)
    (262 nl_sys_newfstatat 4) (263 nl_sys_unlinkat 3)
    (264 nl_sys_renameat 4) (265 nl_sys_linkat 5) (266 nl_sys_symlinkat 3)
    (267 nl_sys_readlinkat 4) (268 nl_sys_fchmodat 3)
    (269 nl_sys_faccessat 3) (271 nl_sys_ppoll 4) (280 nl_sys_utimensat 4)
    (288 nl_sys_accept4 4) (292 nl_sys_dup3 3) (293 nl_sys_pipe2 2)
    (302 nl_sys_prlimit64 4) (316 nl_sys_renameat2 5)
    (318 nl_sys_getrandom 2) (439 nl_sys_faccessat2 4))
  "Rows (NUMBER FUNCTION ARGUMENTS) of the calls that translate something.")

(defconst nelisp-darwin-libsystem-absent
  '((28 . madvise) (155 . pivot_root) (165 . mount) (272 . unshare) (332 . statx))
  "Calls (NUMBER . NAME) that code of the runtime makes although macOS lacks them.
Each caller handles ENOSYS, the answer that it gets.")

(defun nelisp-darwin-libsystem-calls ()
  "Return all rows (NUMBER FUNCTION ARGUMENTS), sorted by number."
  (sort (append
         (delq nil (mapcar (lambda (row)
                             (and (nth 1 row)
                                  (list (car row)
                                        (intern (format "nl_sys_%s" (nth 1 row)))
                                        (nth 2 row))))
                           nelisp-darwin-libsystem--plain-calls))
         (copy-sequence nelisp-darwin-libsystem--calls))
        (lambda (a b) (< (car a) (car b)))))

(defun nelisp-darwin-libsystem--plain-forms ()
  "Return the functions of `nelisp-darwin-libsystem--plain-calls'."
  (delq nil
        (mapcar
         (lambda (row)
           (pcase-let* ((`(,_ ,name ,count ,long) row)
                        (args (cl-subseq '(a b c d e f) 0 count)))
             (and name
                  `(defun ,(intern (format "nl_sys_%s" name)) ,args
                     (,(if long 'nl_dl_ret64 'nl_dl_ret)
                      (extern-call ,name ,@args))))))
         nelisp-darwin-libsystem--plain-calls)))

(defun nelisp-darwin-libsystem--dispatch (rows)
  "Return a form that searches ROWS for the number `nr'."
  (if (cdr rows)
      (let* ((half (/ (length rows) 2)) (right (nthcdr half rows)))
        `(if (< nr ,(car (car right)))
             ,(nelisp-darwin-libsystem--dispatch (cl-subseq rows 0 half))
           ,(nelisp-darwin-libsystem--dispatch right)))
    (pcase-let ((`(,number ,function ,count) (car rows)))
      `(if (= nr ,number)
           (,function ,@(cl-subseq '(a b c d e f) 0 count))
         -38))))

(defconst nelisp-darwin-libsystem--helpers
  '((defun nl_dl_i32 (value)
      (let ((low (logand value 4294967295)))
        (if (> low 2147483647) (- low 4294967296) low)))
    (defun nl_dl_errno_linux (code)
      (:errno code))
    (defun nl_dl_errno ()
      (- 0 (nl_dl_errno_linux (ptr-read-u32 (extern-call ___error) 0))))
    ;; The result of a C function: -1 becomes the negative error number.
    (defun nl_dl_ret (result)
      (let ((value (nl_dl_i32 result)))
        (if (= value -1) (nl_dl_errno) value)))
    (defun nl_dl_ret64 (result)
      (if (= result -1) (nl_dl_errno) result))
    (defun nl_dl_copy (to from count)
      (let ((i 0))
        (seq (while (< i count)
               (seq (ptr-write-u8 to i (ptr-read-u8 from i))
                    (setq i (+ i 1))))
             count)))
    (defun nl_dl_zero (to count)
      (let ((i 0))
        (seq (while (< i count)
               (seq (ptr-write-u8 to i 0) (setq i (+ i 1))))
             0)))
    ;; Directories.
    (defun nl_dl_dir_find (fd)
      (let ((entry (data-addr nl_dl_state)) (i 0) (found 0))
        (seq (while (and (= found 0) (< i 64))
               (seq (if (= (ptr-read-u64 entry 0) (+ fd 1))
                        (setq found entry)
                      (setq entry (+ entry 24)))
                    (setq i (+ i 1))))
             found)))
    (defun nl_dl_dir_open (fd)
      (let ((entry (nl_dl_dir_find fd)))
        (if (/= entry 0) entry
          (let ((free (nl_dl_dir_find -1)))
            (if (= free 0) -24
              (let ((stream (extern-call fdopendir fd)))
                (if (= stream 0) (nl_dl_errno)
                  (seq (ptr-write-u64 free 0 (+ fd 1))
                       (ptr-write-u64 free 8 stream)
                       (ptr-write-u64 free 16 0)
                       free))))))))
    ;; closedir also closes the descriptor.
    (defun nl_sys_close (fd)
      (let ((entry (if (< fd 0) 0 (nl_dl_dir_find fd))))
        (if (= entry 0) (nl_dl_ret (extern-call close fd))
          (let ((stream (ptr-read-u64 entry 8)))
            (seq (ptr-write-u64 entry 0 0)
                 (nl_dl_ret (extern-call closedir stream)))))))
    (defun nl_dl_dirent_put (dirent buffer room)
      (let* ((name (+ dirent (:d dirent.d_name)))
             (length (ptr-read-u16 dirent (:d dirent.d_namlen)))
             (size (logand (+ length 27) -8)))
        (if (> size room) 0
          (seq (nl_dl_zero buffer size)
               (ptr-write-u64 buffer 0 (ptr-read-u64 dirent (:d dirent.d_ino)))
               (ptr-write-u16 buffer (:l dirent.d_reclen) size)
               (ptr-write-u8 buffer (:l dirent.d_type)
                             (ptr-read-u8 dirent (:d dirent.d_type)))
               (nl_dl_copy (+ buffer (:l dirent.d_name)) name length)
               size))))
    (defun nl_sys_getdents64 (fd buffer room)
      (let ((entry (nl_dl_dir_open fd)))
        (if (and (< entry 0) (> entry -4096)) entry
          (let ((used 0) (more 1) (failure 0))
            (seq
             (while (= more 1)
               (let ((dirent (ptr-read-u64 entry 16)))
                 (seq
                  (if (= dirent 0)
                      (seq (ptr-write-u32 (extern-call ___error) 0 0)
                           (setq dirent
                                 (extern-call readdir (ptr-read-u64 entry 8))))
                    0)
                  (if (= dirent 0)
                      (seq (setq failure (nl_dl_errno)) (setq more 0))
                    (let ((size (nl_dl_dirent_put dirent (+ buffer used)
                                                  (- room used))))
                      (if (= size 0)
                          (seq (ptr-write-u64 entry 16 dirent)
                               (setq more 0)
                               (if (= used 0) (setq failure -22) 0))
                        (seq (ptr-write-u64 entry 16 0)
                             (setq used (+ used size)))))))))
             (if (= used 0) failure used))))))
    (defun nl_sys_lseek (fd offset whence)
      (let ((entry (if (< fd 0) 0 (nl_dl_dir_find fd))))
        (if (and (/= entry 0) (and (= offset 0) (= whence 0)))
            (seq (extern-call rewinddir (ptr-read-u64 entry 8))
                 (ptr-write-u64 entry 16 0)
                 0)
          (nl_dl_ret64 (extern-call lseek fd offset whence)))))
    ;; Files.
    (defun nl_dl_open_flags (flags)
      (logior (logand flags 3)
              (:to-d flags O_NONBLOCK O_APPEND O_CREAT O_TRUNC O_EXCL
                     O_NOFOLLOW O_NOCTTY O_DIRECTORY O_CLOEXEC)))
    (defun nl_dl_at (fd)
      (if (= (nl_dl_i32 fd) (:l AT_FDCWD)) (:d AT_FDCWD) fd))
    ;; "/dev/pts/N" names the terminal that TIOCGPTN numbered: "/dev/ttysN",
    ;; with at least three digits.
    (defun nl_dl_pts_p (path)
      (if (= (:prefix path "/dev/pts/") 0) 0
        (if (and (>= (ptr-read-u8 path 9) 48) (<= (ptr-read-u8 path 9) 57))
            1 0)))
    (defun nl_dl_pts_name (path name)
      (let ((digits 0) (i 0))
        (seq
         (while (and (< digits 8)
                     (and (>= (ptr-read-u8 path (+ 9 digits)) 48)
                          (<= (ptr-read-u8 path (+ 9 digits)) 57)))
           (setq digits (+ digits 1)))
         (nl_dl_zero name 32)
         (:put name 0 "/dev/ttys")
         (while (< (+ i digits) 3)
           (seq (ptr-write-u8 name (+ 9 i) 48) (setq i (+ i 1))))
         (nl_dl_copy (+ name (+ 9 i)) (+ path 9) digits)
         name)))
    ;; PATH, or its name on macOS, written to the 32 bytes at NAME.
    (defun nl_dl_path (path name)
      (if (= (nl_dl_pts_p path) 1) (nl_dl_pts_name path name) path))
    (defun nl_sys_openat (fd path flags mode)
      (let ((name (frame-alloc 32)))
        (nl_dl_ret (extern-call openat (nl_dl_at fd) (nl_dl_path path name)
                                (nl_dl_open_flags flags)
                                (:varargs (:i64 mode))))))
    (defun nl_sys_open (path flags mode)
      (nl_sys_openat (:l AT_FDCWD) path flags mode))
    (defun nl_sys_creat (path mode)
      (nl_sys_openat (:l AT_FDCWD) path
                     (+ (:l O_WRONLY) (+ (:l O_CREAT) (:l O_TRUNC))) mode))
    (defun nl_dl_stat_linux (status from to)
      (if (< status 0) status
        (seq
         (nl_dl_zero to (:l stat.sizeof))
         (ptr-write-u64 to (:l stat.st_dev) (ptr-read-u32 from (:d stat.st_dev)))
         (ptr-write-u64 to (:l stat.st_ino) (ptr-read-u64 from (:d stat.st_ino)))
         (ptr-write-u64 to (:l stat.st_nlink)
                        (ptr-read-u16 from (:d stat.st_nlink)))
         (ptr-write-u32 to (:l stat.st_mode)
                        (ptr-read-u16 from (:d stat.st_mode)))
         (ptr-write-u32 to (:l stat.st_uid) (ptr-read-u32 from (:d stat.st_uid)))
         (ptr-write-u32 to (:l stat.st_gid) (ptr-read-u32 from (:d stat.st_gid)))
         (ptr-write-u64 to (:l stat.st_rdev)
                        (ptr-read-u32 from (:d stat.st_rdev)))
         (ptr-write-u64 to (:l stat.st_size)
                        (ptr-read-u64 from (:d stat.st_size)))
         (ptr-write-u64 to (:l stat.st_blksize)
                        (ptr-read-u32 from (:d stat.st_blksize)))
         (ptr-write-u64 to (:l stat.st_blocks)
                        (ptr-read-u64 from (:d stat.st_blocks)))
         (nl_dl_copy (+ to (:l stat.st_atime)) (+ from (:d stat.st_atime)) 16)
         (nl_dl_copy (+ to (:l stat.st_mtime)) (+ from (:d stat.st_mtime)) 16)
         (nl_dl_copy (+ to (:l stat.st_ctime)) (+ from (:d stat.st_ctime)) 16)
         0)))
    (defun nl_sys_stat (path buffer)
      (let ((own (frame-alloc 144)) (name (frame-alloc 32)))
        (nl_dl_stat_linux
         (nl_dl_ret (extern-call stat (nl_dl_path path name) own)) own buffer)))
    (defun nl_sys_lstat (path buffer)
      (let ((own (frame-alloc 144)) (name (frame-alloc 32)))
        (nl_dl_stat_linux
         (nl_dl_ret (extern-call lstat (nl_dl_path path name) own)) own buffer)))
    (defun nl_sys_fstat (fd buffer)
      (let ((own (frame-alloc 144)))
        (nl_dl_stat_linux (nl_dl_ret (extern-call fstat fd own)) own buffer)))
    (defun nl_dl_at_flags (flags)
      (:to-d flags AT_SYMLINK_NOFOLLOW AT_SYMLINK_FOLLOW))
    (defun nl_sys_newfstatat (fd path buffer flags)
      (if (and (/= (logand flags (:l AT_EMPTY_PATH)) 0)
               (= (ptr-read-u8 path 0) 0))
          (nl_sys_fstat fd buffer)
        (let ((own (frame-alloc 144)) (name (frame-alloc 32)))
          (nl_dl_stat_linux
           (nl_dl_ret (extern-call fstatat (nl_dl_at fd)
                                   (nl_dl_path path name) own
                                   (nl_dl_at_flags flags)))
           own buffer))))
    ;; AT_EACCESS and AT_REMOVEDIR are the same bit on Linux.
    (defun nl_sys_faccessat2 (fd path mode flags)
      (let ((name (frame-alloc 32)))
        (nl_dl_ret (extern-call faccessat (nl_dl_at fd) (nl_dl_path path name)
                                mode
                                (logior (nl_dl_at_flags flags)
                                        (:to-d flags AT_EACCESS))))))
    (defun nl_sys_faccessat (fd path mode) (nl_sys_faccessat2 fd path mode 0))
    (defun nl_sys_access (path mode)
      (nl_sys_faccessat2 (:l AT_FDCWD) path mode 0))
    (defun nl_sys_unlinkat (fd path flags)
      (nl_dl_ret (extern-call unlinkat (nl_dl_at fd) path
                              (:to-d flags AT_REMOVEDIR))))
    (defun nl_sys_mkdirat (fd path mode)
      (nl_dl_ret (extern-call mkdirat (nl_dl_at fd) path mode)))
    (defun nl_sys_fchownat (fd path uid gid flags)
      (nl_dl_ret (extern-call fchownat (nl_dl_at fd) path uid gid
                              (nl_dl_at_flags flags))))
    (defun nl_sys_fchmodat (fd path mode)
      (nl_dl_ret (extern-call fchmodat (nl_dl_at fd) path mode 0)))
    (defun nl_sys_renameat (fd1 path1 fd2 path2)
      (nl_dl_ret (extern-call renameat (nl_dl_at fd1) path1
                              (nl_dl_at fd2) path2)))
    (defun nl_sys_renameat2 (fd1 path1 fd2 path2 flags)
      (if (= flags 0) (nl_sys_renameat fd1 path1 fd2 path2)
        (if (= (logand flags -4) 0)
            (nl_dl_ret
             (extern-call renameatx_np (nl_dl_at fd1) path1 (nl_dl_at fd2) path2
                          (logior (if (= (logand flags (:l RENAME_NOREPLACE)) 0)
                                      0 (:d RENAME_EXCL))
                                  (if (= (logand flags (:l RENAME_EXCHANGE)) 0)
                                      0 (:d RENAME_SWAP)))))
          -22)))
    (defun nl_sys_linkat (fd1 path1 fd2 path2 flags)
      (nl_dl_ret (extern-call linkat (nl_dl_at fd1) path1 (nl_dl_at fd2) path2
                              (nl_dl_at_flags flags))))
    ;; link of macOS follows a symbolic link, that of Linux does not.
    (defun nl_sys_link (path1 path2)
      (nl_sys_linkat (:l AT_FDCWD) path1 (:l AT_FDCWD) path2 0))
    (defun nl_sys_symlinkat (target fd path)
      (nl_dl_ret (extern-call symlinkat target (nl_dl_at fd) path)))
    (defun nl_sys_readlinkat (fd path buffer size)
      (nl_dl_ret64 (extern-call readlinkat (nl_dl_at fd) path buffer size)))
    ;; The names below /proc that the runtime reads: its own file, the
    ;; current directory and the file of a descriptor.
    (defun nl_dl_self_p (path)
      (:string= path "/proc/self/exe"))
    ;; The LENGTH of the string at TEXT, at most SIZE bytes of it in BUFFER.
    (defun nl_dl_answer_link (text buffer size)
      (let ((length (nl_dl_strlen text)))
        (seq (nl_dl_copy buffer text (if (< length size) length size))
             (if (< length size) length size))))
    (defun nl_dl_cwd_link (buffer size)
      (let ((real (frame-alloc 1024)))
        (if (= (extern-call getcwd real 1024) 0) (nl_dl_errno)
          (nl_dl_answer_link real buffer size))))
    ;; DIGITS is the rest of "/proc/self/fd/N".  50 is F_GETPATH of
    ;; <sys/fcntl.h>; it writes at most 1024 bytes.
    (defun nl_dl_fd_link (digits buffer size)
      (let ((real (frame-alloc 1024)) (fd 0) (i 0))
        (seq
         (while (and (>= (ptr-read-u8 digits i) 48)
                     (<= (ptr-read-u8 digits i) 57))
           (seq (setq fd (+ (* fd 10) (- (ptr-read-u8 digits i) 48)))
                (setq i (+ i 1))))
         (if (or (= i 0) (/= (ptr-read-u8 digits i) 0)) -2
           (if (< (nl_dl_i32 (extern-call fcntl fd 50 (:varargs (:i64 real)))) 0)
               ;; A closed descriptor has no name below /proc.
               (let ((error (nl_dl_errno))) (if (= error -9) -2 error))
             (nl_dl_answer_link real buffer size))))))
    (defun nl_sys_readlink (path buffer size)
      (if (= (:string= path "/proc/self/cwd") 1) (nl_dl_cwd_link buffer size)
        (if (= (:prefix path "/proc/self/fd/") 1)
            (nl_dl_fd_link (+ path 14) buffer size)
          (nl_dl_readlink_exe path buffer size))))
    (defun nl_dl_readlink_exe (path buffer size)
      (if (= (nl_dl_self_p path) 0)
          (nl_dl_ret64 (extern-call readlink path buffer size))
        (let* ((name (frame-alloc 2048)) (real (frame-alloc 1024))
               (room (frame-alloc 16)))
          (seq
           (ptr-write-u32 room 0 2048)
           (if (/= (nl_dl_i32 (extern-call __NSGetExecutablePath name room)) 0)
               -36
             (if (= (extern-call realpath name real) 0) (nl_dl_errno)
               (nl_dl_answer_link real buffer size)))))))
    (defun nl_dl_utime_nsec (value)
      (if (= value (:l UTIME_NOW)) (:d UTIME_NOW)
        (if (= value (:l UTIME_OMIT)) (:d UTIME_OMIT) value)))
    (defun nl_sys_utimensat (fd path times flags)
      (let ((own (frame-alloc 32)))
        (seq
         (if (= times 0) 0
           (seq (ptr-write-u64 own 0 (ptr-read-u64 times 0))
                (ptr-write-u64 own 8 (nl_dl_utime_nsec (ptr-read-u64 times 8)))
                (ptr-write-u64 own 16 (ptr-read-u64 times 16))
                (ptr-write-u64 own 24
                               (nl_dl_utime_nsec (ptr-read-u64 times 24)))))
         (if (= path 0)
             (nl_dl_ret (extern-call futimens fd (if (= times 0) 0 own)))
           (nl_dl_ret (extern-call utimensat (nl_dl_at fd) path
                                   (if (= times 0) 0 own)
                                   (nl_dl_at_flags flags)))))))
    (defun nl_dl_strlen (string)
      (let ((i 0))
        (seq (while (/= (ptr-read-u8 string i) 0) (setq i (+ i 1))) i)))
    ;; The Linux system call answers the length with the final NUL.
    (defun nl_sys_getcwd (buffer size)
      (if (= (extern-call getcwd buffer size) 0) (nl_dl_errno)
        (+ (nl_dl_strlen buffer) 1)))
    (defun nl_sys_sync () (seq (extern-call sync) 0))
    (defun nl_dl_set_cloexec (fd)
      (nl_dl_ret (extern-call fcntl fd (:d F_SETFD)
                              (:varargs (:i64 (:d FD_CLOEXEC))))))
    (defun nl_dl_set_nonblock (fd)
      (let ((flags (nl_dl_ret (extern-call fcntl fd (:d F_GETFL)
                                           (:varargs (:i64 0))))))
        (if (< flags 0) flags
          (nl_dl_ret (extern-call fcntl fd (:d F_SETFL)
                                  (:varargs (:i64 (logior flags
                                                          (:d O_NONBLOCK)))))))))
    ;; FLAGS are O_CLOEXEC and O_NONBLOCK of Linux, whose values SOCK_CLOEXEC
    ;; and SOCK_NONBLOCK share.
    (defun nl_dl_fd_flags (fd flags)
      (if (< fd 0) fd
        (seq (if (= (logand flags (:l O_CLOEXEC)) 0) 0 (nl_dl_set_cloexec fd))
             (if (= (logand flags (:l O_NONBLOCK)) 0) 0 (nl_dl_set_nonblock fd))
             fd)))
    (defun nl_sys_pipe2 (pair flags)
      (let ((status (nl_dl_ret (extern-call pipe pair))))
        (if (< status 0) status
          (seq (nl_dl_fd_flags (ptr-read-u32 pair 0) flags)
               (nl_dl_fd_flags (ptr-read-u32 pair 4) flags)
               0))))
    (defun nl_sys_pipe (pair) (nl_sys_pipe2 pair 0))
    (defun nl_sys_dup2 (from to)
      (let ((entry (if (or (< to 0) (= from to)) 0 (nl_dl_dir_find to))))
        (seq (if (= entry 0) 0 (nl_sys_close to))
             (nl_dl_ret (extern-call dup2 from to)))))
    (defun nl_sys_dup3 (from to flags)
      (if (= from to) -22
        (nl_dl_fd_flags (nl_sys_dup2 from to) (logand flags (:l O_CLOEXEC)))))
    ;; struct flock: Linux {type whence start len pid}, macOS {start len pid
    ;; type whence}.
    (defun nl_dl_flock (fd command lock)
      (let* ((own (frame-alloc 24))
             (type (ptr-read-u16 lock (:l flock.l_type)))
             (status 0))
        (seq
         (ptr-write-u64 own (:d flock.l_start)
                        (ptr-read-u64 lock (:l flock.l_start)))
         (ptr-write-u64 own (:d flock.l_len) (ptr-read-u64 lock (:l flock.l_len)))
         (ptr-write-u32 own (:d flock.l_pid) 0)
         (ptr-write-u16 own (:d flock.l_type)
                        (if (= type (:l F_RDLCK)) (:d F_RDLCK)
                          (if (= type (:l F_WRLCK)) (:d F_WRLCK) (:d F_UNLCK))))
         (ptr-write-u16 own (:d flock.l_whence)
                        (ptr-read-u16 lock (:l flock.l_whence)))
         (setq status (nl_dl_ret (extern-call fcntl fd command
                                              (:varargs (:i64 own)))))
         (if (and (= command (:d F_GETLK)) (>= status 0))
             (seq
              (setq type (ptr-read-u16 own (:d flock.l_type)))
              (ptr-write-u16 lock (:l flock.l_type)
                             (if (= type (:d F_RDLCK)) (:l F_RDLCK)
                               (if (= type (:d F_WRLCK)) (:l F_WRLCK)
                                 (:l F_UNLCK))))
              (ptr-write-u16 lock (:l flock.l_whence)
                             (ptr-read-u16 own (:d flock.l_whence)))
              (ptr-write-u64 lock (:l flock.l_start)
                             (ptr-read-u64 own (:d flock.l_start)))
              (ptr-write-u64 lock (:l flock.l_len)
                             (ptr-read-u64 own (:d flock.l_len)))
              (ptr-write-u32 lock (:l flock.l_pid)
                             (ptr-read-u32 own (:d flock.l_pid))))
           0)
         status)))
    (defun nl_sys_fcntl (fd command value)
      (if (<= command 2)
          (nl_dl_ret (extern-call fcntl fd command (:varargs (:i64 value))))
        (if (= command (:l F_GETFL))
            (let ((flags (nl_dl_ret (extern-call fcntl fd (:d F_GETFL)
                                                 (:varargs (:i64 0))))))
              (if (< flags 0) flags
                (logior (logand flags 3)
                        (:to-l flags O_NONBLOCK O_APPEND))))
          (if (= command (:l F_SETFL))
              (nl_dl_ret (extern-call fcntl fd (:d F_SETFL)
                                      (:varargs (:i64 (nl_dl_open_flags value)))))
            (if (= command (:l F_GETLK)) (nl_dl_flock fd (:d F_GETLK) value)
              (if (= command (:l F_SETLK)) (nl_dl_flock fd (:d F_SETLK) value)
                (if (= command (:l F_SETLKW))
                    (nl_dl_flock fd (:d F_SETLKW) value)
                  (if (= command (:l F_DUPFD_CLOEXEC))
                      (nl_dl_ret (extern-call fcntl fd (:d F_DUPFD_CLOEXEC)
                                              (:varargs (:i64 value))))
                    -22))))))))
    ;; Memory.  Pages have 16 KiB; the callers know pages of 4 KiB.
    (defun nl_dl_jit_find (address)
      (let ((entry (+ (data-addr nl_dl_state) 1536)) (i 0) (found 0))
        (seq (while (and (= found 0) (< i 64))
               (let ((start (ptr-read-u64 entry 0)))
                 (seq (if (and (/= start 0)
                               (and (>= address start)
                                    (< address (+ start (ptr-read-u64 entry 8)))))
                          (setq found entry)
                        (setq entry (+ entry 16)))
                      (setq i (+ i 1)))))
             found)))
    (defun nl_dl_jit_add (address length)
      (let ((entry (+ (data-addr nl_dl_state) 1536)) (i 0) (done 0))
        (seq (while (and (= done 0) (< i 64))
               (seq (if (= (ptr-read-u64 entry 0) 0)
                        (seq (ptr-write-u64 entry 0 address)
                             (ptr-write-u64 entry 8 length)
                             (setq done 1))
                      (setq entry (+ entry 16)))
                    (setq i (+ i 1))))
             done)))
    ;; Generated code.  A MAP_JIT mapping is writable or executable for a
    ;; thread, never both: a new one is writable, and a later mprotect with
    ;; PROT_EXEC makes it executable.
    (defun nl_dl_mmap_jit (address length flags)
      (let ((result (extern-call mmap address length 7
                                 (logior flags (:d MAP_JIT)) -1 0)))
        (if (= result -1) (nl_dl_errno)
          (if (= (nl_dl_jit_add result length) 0)
              (seq (extern-call munmap result length) -12)
            (seq (extern-call pthread_jit_write_protect_np 0) result)))))
    ;; MAP_FIXED for a piece that is no whole page: fill the memory in place.
    ;; The caller owns the range already, as MAP_FIXED demands, but may only
    ;; have reserved it with PROT_NONE: the pages that hold the piece get
    ;; PROT first.  Without any access only the whole pages inside change, so
    ;; that a neighbour keeps what it has.
    (defun nl_dl_mmap_protect (address length prot)
      (let ((start (logand address -16384))
            (end (logand (+ (+ address length) 16383) -16384)))
        (seq
         (if (= prot 0)
             (seq (setq start (logand (+ address 16383) -16384))
                  (setq end (logand (+ address length) -16384))) 0)
         (if (<= end start) 0
           (nl_dl_ret (extern-call mprotect start (- end start) prot))))))
    (defun nl_dl_mmap_fill (address length prot fd offset)
      (let ((done 0) (count 1) (status 0))
        (seq
         (setq status (nl_dl_mmap_protect address length (logior prot 3)))
         (if (< status 0) (setq count status) 0)
         (if (< fd 0) 0
           (while (and (> count 0) (< done length))
             (seq (setq count (nl_dl_ret64
                               (extern-call pread fd (+ address done)
                                            (- length done) (+ offset done))))
                  (if (= count -4) (setq count 1)
                    (if (> count 0) (setq done (+ done count)) 0)))))
         (if (< count 0) count
           (seq (extern-call memset (+ address done) 0 (- length done))
                (if (= (logand prot 3) 3) 0
                  (nl_dl_mmap_protect address length prot))
                address)))))
    (defun nl_sys_mmap (address length prot flags fd offset)
      (let* ((anonymous (logand flags (:l MAP_ANON)))
             (fixed (logand flags (:l MAP_FIXED)))
             (extra (logand offset 16383))
             (mode (logior (logand flags 3)
                           (:to-d flags MAP_FIXED MAP_NORESERVE MAP_ANON)))
             (own-fd (if (= anonymous 0) fd -1))
             (result 0))
        (if (and (/= anonymous 0)
                 (and (= fixed 0) (/= (logand prot (:l PROT_EXEC)) 0)))
            (nl_dl_mmap_jit address length mode)
          (if (and (/= fixed 0)
                   (/= (logand (logior address (logior length extra)) 16383) 0))
              (if (and (= anonymous 0)
                       (= (logand flags 3) (:l MAP_SHARED)))
                  -22
                (nl_dl_mmap_fill address length (logand prot 7)
                                 own-fd offset))
            (seq
             (setq result
                   (extern-call mmap address (+ length extra) prot mode own-fd
                                (- offset extra)))
             (if (= result -1) (nl_dl_errno)
               (if (and (/= (logand flags (:l MAP_FIXED_NOREPLACE)) 0)
                        (/= result address))
                   (seq (extern-call munmap result (+ length extra)) -17)
                 (+ result extra))))))))
    ;; Only whole pages go: a page shared with a neighbour stays.
    (defun nl_sys_munmap (address length)
      (let* ((start (logand (+ address 16383) -16384))
             (end (logand (+ address length) -16384))
             (entry (nl_dl_jit_find address)))
        (seq
         (if (= (logand address 16383) 0)
             (setq end (logand (+ (+ address length) 16383) -16384)) 0)
         (if (and (/= entry 0) (= (ptr-read-u64 entry 0) address))
             (ptr-write-u64 entry 0 0) 0)
         (if (<= end start) 0
           (nl_dl_ret (extern-call munmap start (- end start)))))))
    (defun nl_sys_mprotect (address length prot)
      (let ((executable (logand prot (:l PROT_EXEC))) (status 0))
        (if (/= (nl_dl_jit_find address) 0)
            (seq
             (extern-call pthread_jit_write_protect_np
                          (if (= executable 0) 0 1))
             (if (= executable 0) 0
               (extern-call sys_icache_invalidate address length))
             0)
          (let* ((start (logand address -16384))
                 (end (logand (+ (+ address length) 16383) -16384)))
            (seq
             (setq status (nl_dl_ret (extern-call mprotect start (- end start)
                                                  prot)))
             (if (or (= executable 0) (< status 0)) status
               (seq (extern-call sys_icache_invalidate address length) 0)))))))
    ;; Time.
    (defun nl_dl_timeval_linux (time)
      (ptr-write-u64 time 8 (ptr-read-u32 time (:d timeval.tv_usec))))
    (defun nl_sys_gettimeofday (time _zone)
      (let ((status (nl_dl_ret (extern-call gettimeofday time 0))))
        (seq (if (or (< status 0) (= time 0)) 0 (nl_dl_timeval_linux time))
             status)))
    (defun nl_sys_time (_place)
      (let ((time (frame-alloc 16)))
        (seq (nl_sys_gettimeofday time 0) (ptr-read-u64 time 0))))
    (defun nl_sys_nanosleep (time rest)
      (nl_dl_ret (extern-call nanosleep time rest)))
    ;; Also the coarse clocks 5 and 6 and the boot clock 7.
    (defun nl_dl_clock (id)
      (if (= id (:l CLOCK_MONOTONIC)) (:d CLOCK_MONOTONIC)
        (if (= id (:l CLOCK_PROCESS_CPUTIME_ID)) (:d CLOCK_PROCESS_CPUTIME_ID)
          (if (= id (:l CLOCK_THREAD_CPUTIME_ID)) (:d CLOCK_THREAD_CPUTIME_ID)
            (if (= id (:l CLOCK_MONOTONIC_RAW)) (:d CLOCK_MONOTONIC_RAW)
              (if (= id 5) 0
                (if (or (= id 6) (= id 7)) (:d CLOCK_MONOTONIC) id)))))))
    (defun nl_sys_clock_gettime (id time)
      (nl_dl_ret (extern-call clock_gettime (nl_dl_clock id) time)))
    (defun nl_sys_monotonic_ns (_pad)
      (let ((time (frame-alloc 16)))
        (seq (ptr-write-u64 time 0 0)
             (ptr-write-u64 time 8 0)
             (nl_sys_clock_gettime (:l CLOCK_MONOTONIC) time)
             (+ (* (ptr-read-u64 time 0) 1000000000) (ptr-read-u64 time 8)))))
    (defun nl_sys_clock_getres (id time)
      (nl_dl_ret (extern-call clock_getres (nl_dl_clock id) time)))
    (defun nl_sys_clock_nanosleep (id flags time rest)
      (if (= (logand flags (:l TIMER_ABSTIME)) 0) (nl_sys_nanosleep time rest)
        (let* ((own (frame-alloc 16)) (status (nl_sys_clock_gettime id own))
               (left (- (+ (* (ptr-read-u64 time 0) 1000000000)
                           (ptr-read-u64 time 8))
                        (+ (* (ptr-read-u64 own 0) 1000000000)
                           (ptr-read-u64 own 8)))))
          (if (< status 0) status
            (if (<= left 0) 0
              (seq (ptr-write-u64 own 0 (/ left 1000000000))
                   (ptr-write-u64 own 8 (mod left 1000000000))
                   (nl_sys_nanosleep own 0)))))))
    ;; Signals.  The numbers are those of macOS on both sides.
    (defun nl_sys_sigaction (number new old)
      (let ((own (frame-alloc 16)) (before (frame-alloc 16)) (flags 0)
            (status 0))
        (seq
         (if (= new 0) 0
           (seq
            (setq flags (ptr-read-u64 new 8))
            (ptr-write-u64 own (:d sigaction.sa_handler) (ptr-read-u64 new 0))
            (ptr-write-u32 own (:d sigaction.sa_mask) (ptr-read-u32 new 24))
            (ptr-write-u32 own (:d sigaction.sa_flags)
                           (:to-d flags SA_NOCLDSTOP SA_NOCLDWAIT SA_SIGINFO
                                  SA_ONSTACK SA_RESTART SA_NODEFER
                                  SA_RESETHAND))))
         (setq status
               (nl_dl_ret (extern-call sigaction number (if (= new 0) 0 own)
                                       before)))
         (if (or (< status 0) (= old 0)) status
           (seq
            (setq flags (ptr-read-u32 before (:d sigaction.sa_flags)))
            (ptr-write-u64 old 0 (ptr-read-u64 before (:d sigaction.sa_handler)))
            (ptr-write-u64 old 8
                           (:to-l flags SA_NOCLDSTOP SA_NOCLDWAIT SA_SIGINFO
                                  SA_ONSTACK SA_RESTART SA_NODEFER
                                  SA_RESETHAND))
            (ptr-write-u64 old 16 0)
            (ptr-write-u64 old 24 (ptr-read-u32 before (:d sigaction.sa_mask)))
            0)))))
    (defun nl_sys_sigprocmask (how new old)
      (let* ((own (frame-alloc 16))
             (status (nl_dl_i32 (extern-call pthread_sigmask (+ how 1) new own))))
        (if (/= status 0) (- 0 (nl_dl_errno_linux status))
          (seq (if (= old 0) 0 (ptr-write-u64 old 0 (ptr-read-u32 own 0)))
               0))))
    (defun nl_sys_sigpending (set)
      (let* ((own (frame-alloc 16))
             (status (nl_dl_ret (extern-call sigpending own))))
        (seq (if (< status 0) 0 (ptr-write-u64 set 0 (ptr-read-u32 own 0)))
             status)))
    (defun nl_sys_sigsuspend (set) (nl_dl_ret (extern-call sigsuspend set)))
    (defun nl_sys_gettid ()
      (let ((own (frame-alloc 16)))
        (seq (ptr-write-u64 own 0 0)
             (extern-call pthread_threadid_np 0 own)
             (ptr-read-u64 own 0))))
    ;; A thread can signal itself; other threads have no number here.
    (defun nl_sys_tkill (thread number)
      (if (= thread (nl_sys_gettid))
          (- 0 (nl_dl_errno_linux
                (nl_dl_i32 (extern-call pthread_kill (extern-call pthread_self)
                                        number))))
        -3))
    (defun nl_sys_tgkill (_process thread number) (nl_sys_tkill thread number))
    ;; Processes.
    (defun nl_sys_exit (code) (extern-call __exit code))
    (defun nl_dl_rusage_linux (usage)
      (if (= usage 0) 0
        (seq (nl_dl_timeval_linux (+ usage (:d rusage.ru_utime)))
             (nl_dl_timeval_linux (+ usage (:d rusage.ru_stime)))
             ;; Bytes on macOS, KiB on Linux.
             (ptr-write-u64 usage (:l rusage.ru_maxrss)
                            (/ (ptr-read-u64 usage (:d rusage.ru_maxrss))
                               1024)))))
    (defun nl_sys_wait4 (process status options usage)
      (let ((result
             (nl_dl_ret
              (extern-call wait4 process status
                           (:to-d options WNOHANG WUNTRACED WCONTINUED)
                           usage))))
        ;; A continued child is #x137f here (stopped by SIGCONT) and
        ;; #xffff in the Linux vocabulary.
        (seq (if (and (> result 0) (/= status 0))
                 (if (= (ptr-read-u32 status 0) #x137f)
                     (ptr-write-u32 status 0 #xffff)
                   0)
               0)
             (if (> result 0) (nl_dl_rusage_linux usage) 0) result)))
    (defun nl_sys_getrusage (who usage)
      (let ((status (nl_dl_ret (extern-call getrusage who usage))))
        (seq (if (< status 0) 0 (nl_dl_rusage_linux usage)) status)))
    ;; The Linux system call answers 20 - PRIORITY.
    (defun nl_sys_getpriority (which who)
      (seq (ptr-write-u32 (extern-call ___error) 0 0)
           (let* ((value (nl_dl_i32 (extern-call getpriority which who)))
                  (status (nl_dl_errno)))
             (if (and (= value -1) (/= status 0)) status (- 20 value)))))
    ;; 0 cpu, 1 fsize, 2 data, 3 stack, 4 core are equal; 5 (rss) is an
    ;; alias of the address space on macOS.
    (defun nl_dl_rlimit (resource)
      (if (< resource 5) resource
        (if (or (= resource 5) (= resource (:l RLIMIT_AS))) (:d RLIMIT_AS)
          (if (= resource (:l RLIMIT_NPROC)) (:d RLIMIT_NPROC)
            (if (= resource (:l RLIMIT_NOFILE)) (:d RLIMIT_NOFILE)
              (if (= resource (:l RLIMIT_MEMLOCK)) (:d RLIMIT_MEMLOCK) -1))))))
    ;; "No limit" is 2^63 - 1 on macOS and 2^64 - 1 on Linux.
    (defun nl_dl_infinity_linux (value)
      (if (= value 9223372036854775807) -1 value))
    (defun nl_dl_infinity_macos (value)
      (if (= value -1) 9223372036854775807 value))
    (defun nl_sys_getrlimit (resource limits)
      (let ((status (nl_dl_ret (extern-call getrlimit (nl_dl_rlimit resource)
                                            limits))))
        (seq (if (< status 0) 0
               (seq (ptr-write-u64 limits 0
                                   (nl_dl_infinity_linux (ptr-read-u64 limits 0)))
                    (ptr-write-u64 limits 8
                                   (nl_dl_infinity_linux
                                    (ptr-read-u64 limits 8)))))
             status)))
    (defun nl_sys_setrlimit (resource limits)
      (let ((own (frame-alloc 16)))
        (seq (ptr-write-u64 own 0 (nl_dl_infinity_macos (ptr-read-u64 limits 0)))
             (ptr-write-u64 own 8 (nl_dl_infinity_macos (ptr-read-u64 limits 8)))
             (nl_dl_ret (extern-call setrlimit (nl_dl_rlimit resource) own)))))
    (defun nl_sys_prlimit64 (process resource new old)
      (if (and (/= process 0) (/= process (nl_sys_getpid))) -38
        (let ((status (if (= old 0) 0 (nl_sys_getrlimit resource old))))
          (if (or (< status 0) (= new 0)) status
            (nl_sys_setrlimit resource new)))))
    ;; Five fields of 256 bytes against six of 65.
    (defun nl_sys_uname (names)
      (let* ((own (frame-alloc 1280)) (i 0) (length 0)
             (status (nl_dl_ret (extern-call uname own))))
        (if (< status 0) status
          (seq
           (nl_dl_zero names (:l utsname.sizeof))
           (while (< i 5)
             (seq (setq length (nl_dl_strlen (+ own (* i 256))))
                  (nl_dl_copy (+ names (* i 65)) (+ own (* i 256))
                              (if (> length 64) 64 length))
                  (setq i (+ i 1))))
           0))))
    (defun nl_sys_getrandom (buffer length)
      (seq (extern-call arc4random_buf buffer length) length))
    ;; Terminal.  The kernel's struct termios of Linux: iflag 0, oflag 4,
    ;; cflag 8, lflag 12, line 16, 19 characters at 17.
    (defun nl_dl_cc_copy (own linux to-linux)
      (seq (:cc-map)))
    (defun nl_dl_speed_linux (speed)
      (if (= speed 9600) (:l B9600)
        (if (= speed 19200) (:l B19200) (:l B38400))))
    (defun nl_dl_tcgetattr (fd linux)
      (let* ((own (frame-alloc 72)) (flags 0)
             (status (nl_dl_ret (extern-call tcgetattr fd own))))
        (if (< status 0) status
          (seq
           (nl_dl_zero linux 36)
           (setq flags (ptr-read-u64 own (:d termios.c_iflag)))
           (ptr-write-u32 linux 0
                          (logior (logand flags 511)
                                  (:to-l flags IXON IXOFF IXANY IMAXBEL IUTF8)))
           (setq flags (ptr-read-u64 own (:d termios.c_oflag)))
           (ptr-write-u32 linux 4
                          (:to-l flags OPOST ONLCR OCRNL ONOCR ONLRET OXTABS))
           (setq flags (ptr-read-u64 own (:d termios.c_cflag)))
           (ptr-write-u32 linux 8
                          (logior
                           (logior (nl_dl_speed_linux
                                    (ptr-read-u64 own (- (:d termios.sizeof) 8)))
                                   (/ (logand flags (:d CSIZE)) 16))
                           (:to-l flags CSTOPB CREAD PARENB PARODD HUPCL
                                  CLOCAL)))
           (setq flags (ptr-read-u64 own (:d termios.c_lflag)))
           (ptr-write-u32 linux 12
                          (:to-l flags ISIG ICANON ECHO ECHOE ECHOK ECHONL
                                 NOFLSH TOSTOP ECHOCTL ECHOPRT ECHOKE FLUSHO
                                 PENDIN IEXTEN))
           (nl_dl_cc_copy own linux 1)
           0))))
    ;; What Linux has no name for, and the speeds, stay as they are.
    (defun nl_dl_tcsetattr (fd action linux)
      (let* ((own (frame-alloc 72)) (flags 0)
             (status (nl_dl_ret (extern-call tcgetattr fd own))))
        (if (< status 0) status
          (seq
           (setq flags (ptr-read-u32 linux 0))
           (ptr-write-u64 own (:d termios.c_iflag)
                          (logior (logand flags 511)
                                  (:to-d flags IXON IXOFF IXANY IMAXBEL IUTF8)))
           (setq flags (ptr-read-u32 linux 4))
           (ptr-write-u64 own (:d termios.c_oflag)
                          (:to-d flags OPOST ONLCR OCRNL ONOCR ONLRET OXTABS))
           (setq flags (ptr-read-u32 linux 8))
           (ptr-write-u64 own (:d termios.c_cflag)
                          (logior (* (logand flags (:l CSIZE)) 16)
                                  (:to-d flags CSTOPB CREAD PARENB PARODD HUPCL
                                         CLOCAL)))
           (setq flags (ptr-read-u32 linux 12))
           (ptr-write-u64 own (:d termios.c_lflag)
                          (:to-d flags ISIG ICANON ECHO ECHOE ECHOK ECHONL
                                 NOFLSH TOSTOP ECHOCTL ECHOPRT ECHOKE FLUSHO
                                 PENDIN IEXTEN))
           (nl_dl_cc_copy own linux 0)
           (nl_dl_ret (extern-call tcsetattr fd action own))))))
    (defun nl_dl_pts_number (fd place)
      (let ((name (extern-call ptsname fd)) (i 0) (number 0) (c 0))
        (if (= name 0) (nl_dl_errno)
          (seq
           (while (/= (ptr-read-u8 name i) 0)
             (seq (setq c (ptr-read-u8 name i))
                  (setq number (if (and (>= c 48) (<= c 57))
                                   (+ (* number 10) (- c 48))
                                 0))
                  (setq i (+ i 1))))
           (ptr-write-u32 place 0 number)
           0))))
    (defun nl_dl_ioctl (fd request value)
      (nl_dl_ret (extern-call ioctl fd request (:varargs (:i64 value)))))
    (defun nl_sys_ioctl (fd request value)
      (if (= request (:l TCGETS)) (nl_dl_tcgetattr fd value)
        (if (and (>= request (:l TCSETS)) (<= request (:l TCSETSF)))
            (nl_dl_tcsetattr fd (- request (:l TCSETS)) value)
          (:ioctls))))
    ;; Waiting.  poll of macOS answers POLLNVAL for some devices, terminals
    ;; among them; select knows them.
    (defun nl_dl_poll_devices_p (fds count)
      (let ((i 0) (found 0) (fd 0))
        (seq
         (while (and (= found 0) (< i count))
           (seq
            (setq fd (nl_dl_i32 (ptr-read-u32 fds (* i 8))))
            (if (/= (logand (ptr-read-u16 fds (+ (* i 8) 6)) (:d POLLNVAL)) 0)
                (if (and (< fd 1024)
                         (>= (nl_dl_i32 (extern-call fcntl fd (:d F_GETFD)
                                                     (:varargs (:i64 0))))
                             0))
                    (setq found 1) 0)
              0)
            (setq i (+ i 1))))
         found)))
    (defun nl_dl_fdset_add (set fd)
      (ptr-write-u8 set (/ fd 8)
                    (logior (ptr-read-u8 set (/ fd 8)) (shl 1 (logand fd 7)))))
    (defun nl_dl_fdset_p (set fd)
      (logand (shr (ptr-read-u8 set (/ fd 8)) (logand fd 7)) 1))
    (defun nl_dl_poll_select (fds count timeout)
      (let ((readable (frame-alloc 128)) (writable (frame-alloc 128))
            (urgent (frame-alloc 128)) (time (frame-alloc 16))
            (i 0) (top 0) (fd 0) (events 0) (ready 0) (status 0))
        (seq
         (nl_dl_zero readable 128) (nl_dl_zero writable 128)
         (nl_dl_zero urgent 128)
         (while (< i count)
           (seq
            (setq fd (nl_dl_i32 (ptr-read-u32 fds (* i 8))))
            (setq events (ptr-read-u16 fds (+ (* i 8) 4)))
            (if (or (< fd 0) (>= fd 1024)) 0
              (seq
               (if (>= fd top) (setq top (+ fd 1)) 0)
               (if (/= (logand events (:d POLLIN)) 0)
                   (nl_dl_fdset_add readable fd) 0)
               (if (/= (logand events (:d POLLOUT)) 0)
                   (nl_dl_fdset_add writable fd) 0)
               (if (/= (logand events (:d POLLPRI)) 0)
                   (nl_dl_fdset_add urgent fd) 0)))
            (setq i (+ i 1))))
         (ptr-write-u64 time 0 (/ timeout 1000))
         (ptr-write-u64 time 8 (* (mod timeout 1000) 1000))
         (setq status (nl_dl_ret (extern-call select top readable writable urgent
                                              (if (< timeout 0) 0 time))))
         (if (< status 0) status
           (seq
            (setq i 0)
            (while (< i count)
              (seq
               (setq fd (nl_dl_i32 (ptr-read-u32 fds (* i 8))))
               (setq events
                     (if (or (< fd 0) (>= fd 1024)) 0
                       (+ (* (nl_dl_fdset_p readable fd) (:l POLLIN))
                          (+ (* (nl_dl_fdset_p writable fd) (:l POLLOUT))
                             (* (nl_dl_fdset_p urgent fd) (:l POLLPRI))))))
               (ptr-write-u16 fds (+ (* i 8) 6) events)
               (if (= events 0) 0 (setq ready (+ ready 1)))
               (setq i (+ i 1))))
            ready)))))
    (defun nl_sys_poll (fds count timeout)
      (let* ((wait (nl_dl_i32 timeout))
             (status (nl_dl_ret (extern-call poll fds count wait))))
        (if (and (> status 0) (= (nl_dl_poll_devices_p fds count) 1))
            (nl_dl_poll_select fds count wait)
          status)))
    (defun nl_sys_ppoll (fds count time mask)
      (let* ((own (frame-alloc 16)) (status 0)
             (wait (if (= time 0) -1
                     (+ (* (ptr-read-u64 time 0) 1000)
                        (/ (+ (ptr-read-u64 time 8) 999999) 1000000)))))
        (seq
         (if (= mask 0) 0 (nl_sys_sigprocmask (:l SIG_SETMASK) mask own))
         (setq status (nl_sys_poll fds count wait))
         (if (= mask 0) 0 (nl_sys_sigprocmask (:l SIG_SETMASK) own 0))
         status)))
    ;; Sockets.  An address of macOS starts with a length byte and a family
    ;; byte, one of Linux with a family of 16 bits.
    (defun nl_dl_family (family)
      (if (= family (:l AF_INET6)) (:d AF_INET6) family))
    (defun nl_dl_address_macos (from length to)
      (if (or (< length 2) (> length 126)) -22
        (if (and (= (ptr-read-u16 from 0) (:l AF_UNIX))
                 (> length (:d sockaddr_un.sizeof)))
            -36
          (seq (nl_dl_zero to 128)
               (nl_dl_copy to from length)
               (ptr-write-u8 to 0 length)
               (ptr-write-u8 to (:d sockaddr.sa_family)
                             (nl_dl_family (ptr-read-u16 from 0)))
               0))))
    (defun nl_dl_address_linux (own own-length to to-length)
      (let* ((length (ptr-read-u32 own-length 0))
             (room (ptr-read-u32 to-length 0))
             (family (ptr-read-u8 own (:d sockaddr.sa_family))))
        (seq
         (ptr-write-u16 own 0 (if (= family (:d AF_INET6)) (:l AF_INET6) family))
         (nl_dl_copy to own (if (< length room) length room))
         (ptr-write-u32 to-length 0 length)
         0)))
    (defun nl_sys_socket (family type protocol)
      (nl_dl_fd_flags
       (nl_dl_ret (extern-call socket (nl_dl_family family) (logand type 15)
                               protocol))
       type))
    (defun nl_sys_socketpair (family type protocol pair)
      (let ((status (nl_dl_ret (extern-call socketpair (nl_dl_family family)
                                            (logand type 15) protocol pair))))
        (if (< status 0) status
          (seq (nl_dl_fd_flags (ptr-read-u32 pair 0) type)
               (nl_dl_fd_flags (ptr-read-u32 pair 4) type)
               0))))
    (defun nl_sys_connect (fd address length)
      (let* ((own (frame-alloc 128))
             (status (nl_dl_address_macos address length own)))
        (if (< status 0) status
          (nl_dl_ret (extern-call connect fd own length)))))
    (defun nl_sys_bind (fd address length)
      (let* ((own (frame-alloc 128))
             (status (nl_dl_address_macos address length own)))
        (if (< status 0) status
          (nl_dl_ret (extern-call bind fd own length)))))
    ;; The new descriptor inherits O_NONBLOCK on macOS and not on Linux.
    (defun nl_sys_accept4 (fd address length flags)
      (let* ((own (frame-alloc 128)) (size (frame-alloc 16))
             (result 0))
        (seq
         (nl_dl_zero own 128)
         (ptr-write-u32 size 0 128)
         (setq result (nl_dl_ret (extern-call accept fd own size)))
         (if (< result 0) result
           (seq
            (extern-call fcntl result (:d F_SETFL)
                         (:varargs (:i64 (if (= (logand flags (:l O_NONBLOCK)) 0)
                                             0 (:d O_NONBLOCK)))))
            (if (= (logand flags (:l O_CLOEXEC)) 0) 0
              (nl_dl_set_cloexec result))
            (if (= address 0) 0 (nl_dl_address_linux own size address length))
            result)))))
    (defun nl_sys_accept (fd address length)
      (nl_sys_accept4 fd address length 0))
    (defun nl_sys_getsockname (fd address length)
      (let* ((own (frame-alloc 128)) (size (frame-alloc 16)) (status 0))
        (seq (nl_dl_zero own 128)
             (ptr-write-u32 size 0 128)
             (setq status (nl_dl_ret (extern-call getsockname fd own size)))
             (if (< status 0) status
               (nl_dl_address_linux own size address length)))))
    (defun nl_sys_getpeername (fd address length)
      (let* ((own (frame-alloc 128)) (size (frame-alloc 16)) (status 0))
        (seq (nl_dl_zero own 128)
             (ptr-write-u32 size 0 128)
             (setq status (nl_dl_ret (extern-call getpeername fd own size)))
             (if (< status 0) status
               (nl_dl_address_linux own size address length)))))
    (defun nl_dl_message_flags (flags)
      (:to-d flags MSG_OOB MSG_PEEK MSG_WAITALL MSG_DONTWAIT))
    (defun nl_sys_sendto (fd data size flags address length)
      (let* ((own (frame-alloc 128))
             (status (if (= address 0) 0
                       (nl_dl_address_macos address length own))))
        (if (< status 0) status
          (nl_dl_ret64 (extern-call sendto fd data size
                                    (nl_dl_message_flags flags)
                                    (if (= address 0) 0 own)
                                    (if (= address 0) 0 length))))))
    (defun nl_sys_recvfrom (fd data size flags address length)
      (let* ((own (frame-alloc 128)) (own-size (frame-alloc 16)) (result 0))
        (seq (nl_dl_zero own 128)
             (ptr-write-u32 own-size 0 128)
             (setq result (nl_dl_ret64
                           (extern-call recvfrom fd data size
                                        (nl_dl_message_flags flags)
                                        own own-size)))
             (if (or (< result 0) (= address 0)) 0
               (nl_dl_address_linux own own-size address length))
             result)))
    ;; LEVEL and NAME become one number, LEVEL * 65536 + NAME; -1: unknown.
    (defun nl_dl_socket_option (level name)
      (if (= level (:l SOL_SOCKET))
          (let ((option (:socket-options)))
            (if (= option 0) -1 (+ (* (:d SOL_SOCKET) 65536) option)))
        (if (and (= level (:l IPPROTO_TCP)) (= name (:l TCP_NODELAY)))
            (+ (* (:d IPPROTO_TCP) 65536) (:d TCP_NODELAY))
          (if (and (= level (:l IPPROTO_IPV6)) (= name (:l IPV6_V6ONLY)))
              (+ (* (:d IPPROTO_IPV6) 65536) (:d IPV6_V6ONLY))
            -1))))
    (defun nl_sys_setsockopt (fd level name value length)
      (let ((option (nl_dl_socket_option level name)))
        (if (< option 0) -92
          (nl_dl_ret (extern-call setsockopt fd (/ option 65536)
                                  (logand option 65535) value length)))))
    (defun nl_sys_getsockopt (fd level name value length)
      (let ((option (nl_dl_socket_option level name)) (status 0))
        (if (< option 0) -92
          (seq
           (setq status (nl_dl_ret (extern-call getsockopt fd (/ option 65536)
                                                (logand option 65535)
                                                value length)))
           ;; The value of SO_ERROR is an error number.
           (if (and (= status 0)
                    (and (= level (:l SOL_SOCKET)) (= name (:l SO_ERROR))))
               (ptr-write-u32 value 0
                              (nl_dl_errno_linux (ptr-read-u32 value 0)))
             0)
           status))))
    ;; Start.  main's arguments, on a new stack in the shape that the Linux
    ;; kernel gives: ARGC, the arguments, 0, the environment, 0.  Answers the
    ;; address of ARGC, where the new stack begins.
    (defun nl_dl_line_length (text)
      (let ((i 0))
        (seq (while (/= (ptr-read-u8 text i) 10) (setq i (+ i 1))) i)))
    (defun nl_dl_start_failed (code)
      (let ((text (frame-alloc 80)) (end 0) (digits 1) (rest code))
        (seq
         (setq end (:put text 0 "nelisp: cannot mmap the native stack: errno="))
         (while (> rest 9)
           (seq (setq rest (/ rest 10)) (setq digits (+ digits 1))))
         (setq end (+ end digits))
         (ptr-write-u8 text end 10)
         (setq rest code)
         (while (> digits 0)
           (seq (setq end (- end 1))
                (setq digits (- digits 1))
                (ptr-write-u8 text end (+ 48 (mod rest 10)))
                (setq rest (/ rest 10))))
         (nl_sys_write 2 text (+ (nl_dl_line_length text) 1))
         (nl_sys_exit 88))))
    (defun nl_dl_start (argc argv environment)
      (let* ((count (nl_dl_i32 argc)) (variables 0) (i 0) (size (:stack-size))
             (base (nl_sys_mmap 0 size 3 (+ (:l MAP_PRIVATE) (:l MAP_ANON)) -1 0))
             (top 0))
        (if (and (< base 0) (> base -4096)) (nl_dl_start_failed (- 0 base))
          (seq
           (while (/= (ptr-read-u64 environment (* variables 8)) 0)
             (setq variables (+ variables 1)))
           (setq top (logand (- (+ base size) (* (+ (+ count variables) 4) 8))
                             -16))
           (ptr-write-u64 top 0 count)
           (while (< i count)
             (seq (ptr-write-u64 top (* (+ i 1) 8) (ptr-read-u64 argv (* i 8)))
                  (setq i (+ i 1))))
           (ptr-write-u64 top (* (+ count 1) 8) 0)
           (setq i 0)
           (while (< i variables)
             (seq (ptr-write-u64 top (* (+ (+ count i) 2) 8)
                                 (ptr-read-u64 environment (* i 8)))
                  (setq i (+ i 1))))
           (ptr-write-u64 top (* (+ (+ count variables) 2) 8) 0)
           top))))
    ;; Threads.  FUNCTION is a C function of one argument.  BASE and SIZE
    ;; give the stack, whole pages; SIZE 0 asks for the default stack.
    ;; Answers 0 or a negative error number.
    (defun nl_dl_thread_start (function argument base size)
      (let* ((attributes (frame-alloc 64)) (thread (frame-alloc 16))
             (status (nl_dl_i32 (extern-call pthread_attr_init attributes))))
        (seq
         (if (= status 0)
             (setq status
                   (nl_dl_i32 (extern-call pthread_attr_setdetachstate attributes
                                           (:d PTHREAD_CREATE_DETACHED))))
           0)
         (if (and (= status 0) (/= size 0))
             (setq status (nl_dl_i32 (extern-call pthread_attr_setstack attributes
                                                  base size)))
           0)
         (if (= status 0)
             (setq status (nl_dl_i32 (extern-call pthread_create thread attributes
                                                  function argument)))
           0)
         (extern-call pthread_attr_destroy attributes)
         (- 0 (nl_dl_errno_linux status))))))
  "Native functions of the layer; see `nelisp-darwin-libsystem--expand'.")

(defun nelisp-darwin-libsystem--chain (variable rows default)
  "Return nested `if' forms that map VARIABLE through ROWS (FROM TO)."
  (let ((form default))
    (dolist (row (reverse rows) form)
      (setq form `(if (= ,variable ,(car row)) ,(cadr row) ,form)))))

(defun nelisp-darwin-libsystem--compare (variable bytes)
  "Return a form that is 1 when the memory at VARIABLE starts with BYTES.
It reads no byte after the first difference."
  (let ((form 1) (i (length bytes)))
    (dolist (byte (reverse bytes) form)
      (setq i (1- i)
            form `(if (= (ptr-read-u8 ,variable ,i) ,byte) ,form 0)))))

(defun nelisp-darwin-libsystem--expand (form)
  "Return FORM with the generated parts of the helpers filled in."
  (let ((d #'nelisp-darwin-libsystem--d) (l #'nelisp-darwin-libsystem--l))
    (pcase form
      (`(:stack-size) nelisp-darwin-libsystem-stack-size)
      ;; Write STRING, not its end, at BUFFER + OFFSET; answers the next offset.
      (`(:put ,buffer ,offset ,string)
       `(seq ,@(cl-loop for c across string for i from offset
                        collect `(ptr-write-u8 ,buffer ,i ,c))
             ,(+ offset (length string))))
      (`(:prefix ,variable ,string)
       (nelisp-darwin-libsystem--compare variable (append string nil)))
      (`(:string= ,variable ,string)
       (nelisp-darwin-libsystem--compare variable (append string '(0))))
      ;; Numbers up to 34 agree, apart from EDEADLK (11).
      (`(:errno ,code)
       `(if (and (< ,code 35) (/= ,code 11)) ,code
          ,(nelisp-darwin-libsystem--chain
            code (mapcar #'cdr nelisp-darwin-abi-errno-table) 5)))
      ('(:socket-options)
       (nelisp-darwin-libsystem--chain
        'name
        (mapcar (lambda (name) (list (funcall l name) (funcall d name)))
                '(SO_REUSEADDR SO_TYPE SO_ERROR SO_BROADCAST SO_SNDBUF SO_RCVBUF
                  SO_KEEPALIVE SO_LINGER_SEC SO_REUSEPORT SO_RCVTIMEO
                  SO_SNDTIMEO))
        0))
      ('(:ioctls)
       (nelisp-darwin-libsystem--chain
        'request
        (append
         (mapcar (lambda (name)
                   (list (funcall l name)
                         `(nl_dl_ioctl fd ,(funcall d name) value)))
                 '(TIOCGWINSZ TIOCSWINSZ TIOCSCTTY TIOCNOTTY TIOCGPGRP TIOCSPGRP
                   FIONREAD FIONBIO))
         `((,(funcall l 'TIOCGSID)
            (let ((session (nl_dl_ret (extern-call tcgetsid fd))))
              (if (< session 0) session
                (seq (ptr-write-u32 value 0 session) 0))))
           (,(funcall l 'TCFLSH)
            (nl_dl_ret (extern-call tcflush fd (+ value 1))))
           (,(funcall l 'TCSBRK)
            (nl_dl_ret (if (= value 0) (extern-call tcsendbreak fd 0)
                         (extern-call tcdrain fd))))
           ;; Opening the other side needs both; the value 0 unlocks.
           (,(funcall l 'TIOCSPTLCK)
            (let ((status (nl_dl_ret (extern-call grantpt fd))))
              (if (< status 0) status
                (nl_dl_ret (extern-call unlockpt fd)))))
           (,(funcall l 'TIOCGPTN) (nl_dl_pts_number fd value))))
        -25))
      ;; A disabled character is 255 on macOS and 0 on Linux.
      ('(:cc-map)
       `(seq
         ,@(mapcar
            (lambda (name)
              (let ((own (+ (funcall d 'termios.c_cc) (funcall d name)))
                    (linux (+ 17 (funcall l name)))
                    (character (not (memq name '(VMIN VTIME)))))
                `(if (= to-linux 1)
                     (let ((c (ptr-read-u8 own ,own)))
                       (ptr-write-u8 linux ,linux
                                     ,(if character '(if (= c 255) 0 c) 'c)))
                   (let ((c (ptr-read-u8 linux ,linux)))
                     (ptr-write-u8 own ,own
                                   ,(if character '(if (= c 0) 255 c) 'c))))))
            '(VINTR VQUIT VERASE VKILL VEOF VTIME VMIN VSTART VSTOP VSUSP VEOL
              VREPRINT VDISCARD VWERASE VLNEXT VEOL2))))
      ((pred consp) (mapcar #'nelisp-darwin-libsystem--expand form))
      (_ form))))

(defun nelisp-darwin-libsystem--hide-arena-numbers (form)
  "Return FORM without the numbers that the arena rewrite takes for addresses.
`nelisp-standalone-arena-rewrite-source' turns each literal in the arena's
metadata block into an address, and Linux's SA_RESTART is one of them."
  (cond ((and (integerp form) (<= #x10000000 form #x10000fff))
         `(+ #x8000000 ,(- form #x8000000)))
        ((consp form)
         (mapcar #'nelisp-darwin-libsystem--hide-arena-numbers form))
        (t form)))

(defconst nelisp-darwin-libsystem-math-functions
  '("acos" "asin" "atan" "atan2" "ceil" "cos" "exp" "floor" "fmod" "log" "log10"
    "log2" "pow" "rint" "sin" "sqrt" "tan" "trunc")
  "The libm functions of libSystem that the runtime's float builtins call.
The calls are emitted with the builtins, outside this layer's source.")

(defun nelisp-darwin-libsystem-source ()
  "Return the native source of the layer."
  `(seq
    ,@(nelisp-darwin-libsystem--plain-forms)
    ,@(nelisp-darwin-libsystem--hide-arena-numbers
       (nelisp-darwin-libsystem--constants
        (nelisp-darwin-libsystem--expand nelisp-darwin-libsystem--helpers)))
    (defun nl_os_linux_syscall (nr a b c d e f)
      ,(nelisp-darwin-libsystem--dispatch (nelisp-darwin-libsystem-calls)))))

(defun nelisp-darwin-libsystem-imports (&optional form)
  "Return the names of all functions that FORM, by default the layer, imports."
  (let ((names nil)
        (work (list (or form (nelisp-darwin-libsystem-source)))))
    (while work
      (let ((node (pop work)))
        (when (consp node)
          (when (and (eq (car node) 'extern-call)
                     (not (string-prefix-p "nl_" (symbol-name (cadr node)))))
            (cl-pushnew (symbol-name (cadr node)) names
                        :test #'equal))
          (while (consp node) (push (pop node) work)))))
    (sort names #'string<)))

(defun nelisp-darwin-libsystem-rewrite (source)
  "Return SOURCE with every system call made a call of the layer.
SOURCE is not modified.  An error names a number that is neither in the layer
nor in `nelisp-darwin-libsystem-absent', so that a new call in shared code does
not fail for the first time on a Mac."
  (let* ((rows (nelisp-darwin-libsystem-calls))
         (result (list nil))
         (work (list (list source result nil))))
    (while work
      (let* ((task (pop work)) (node (car task)) (parent (cadr task)))
        (when (consp node)
          (pcase node
            ;; A new task with STACK and SIZE that runs START.  clone returns
            ;; twice; pthread_create calls a function.
            (`(let* ((,id (syscall-direct 56 ,_ (+ ,stack ,size) 0 0 0 0)))
                (if (= ,id 0) (,start ,argument) ,rest))
             (setq node `(let* ((,id (nl_dl_thread_start (data-addr ,start)
                                                         ,argument ,stack ,size)))
                           ,rest)))
            ;; The same start where the result of clone is the argument of
            ;; `nl_thread_spawn_after_clone', which keeps it out of a stack
            ;; slot that parent and child would share.  A new task calls
            ;; `nl_thread_run' itself; only the parent gets here.
            (`(nl_thread_spawn_after_clone
               (syscall-direct 56 ,_ (+ ,stack ,size) 0 0 0 0) ,child-env ,base)
             (setq node `(nl_thread_spawn_after_clone
                          (nl_dl_thread_start (data-addr nl_thread_run)
                                              (ptr-read-u64 ,child-env 168)
                                              ,stack ,size)
                          ,child-env ,base)))
            ;; Native code ends a task, not the process, with number 60, as
            ;; the last act of its start function.  That one returns here.
            ('(syscall-direct 60 0 0 0 0 0 0) (setq node '(seq 0))))
          (pcase (car node)
            ('syscall-direct
             (let* ((number (cadr node))
                    (row (and (integerp number) (assq number rows)))
                    (rest (and row (nthcdr (nth 2 row) (cddr node)))))
               (setq node
                     (cond
                      ((and (integerp number) (not row)
                            (not (assq number nelisp-darwin-libsystem-absent)))
                       (error "nelisp-darwin-libsystem: no call %d: %S"
                              number node))
                      ;; Only constants and variables can go unevaluated.
                      ((and row (cl-every (lambda (arg)
                                            (or (atom arg)
                                                (and (eq (car arg) '-)
                                                     (cl-every #'integerp
                                                               (cdr arg)))))
                                          rest))
                       (cons (nth 1 row)
                             (cl-subseq (cddr node) 0 (nth 2 row))))
                      (t (cons 'nl_os_linux_syscall (cdr node)))))))
            ('syscall-direct-store-x1
             (error "nelisp-darwin-libsystem: raw system call: %S" node))))
        (let ((value (if (consp node) (cons nil nil) node)))
          (when (consp node)
            (push (list (cdr node) value t) work)
            (push (list (car node) value nil) work))
          (if (nth 2 task) (setcdr parent value) (setcar parent value)))))
    (car result)))

(provide 'nelisp-darwin-libsystem)

;;; nelisp-darwin-libsystem.el ends here
