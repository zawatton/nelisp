;;; emacs-darwin-info.el --- What macOS says instead of /proc  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `load-average', `memory-info', `process-attributes' and
;; `list-system-processes' on macOS, after GNU Emacs sysdep.c: sysctl and
;; libproc, reached through the private call numbers of
;; lisp/nelisp-darwin-libsystem.el.  The structure offsets are those of
;; test/fixtures/darwin-proc-table.txt, printed from Apple's headers.

;;; Code:

(require 'nl-ffi-memory)

(declare-function syscall-direct "ext:nelisp-runtime" (number a b c d e f))
(declare-function ptr-read-u8 "ext:nelisp-runtime" (ptr offset))
(declare-function ptr-read-u64 "ext:nelisp-runtime" (ptr offset))
(declare-function ptr-write-u64 "ext:nelisp-runtime" (ptr offset value))

(defconst emacs-darwin-info--abi
  '((kinfo.size . 648)
    (kinfo.start-sec . 0)
    (kinfo.start-usec . 8)
    (kinfo.stat . 36)
    (kinfo.pid . 40)
    (kinfo.nice . 242)
    (kinfo.comm . 243)
    (kinfo.uid . 420)
    (kinfo.svgid . 404)
    (kinfo.ppid . 560)
    (kinfo.pgid . 564)
    (kinfo.tpgid . 576) (kinfo.tdev . 572)
    (rusage.user . 16)
    (rusage.system . 24)
    (rusage.pageins . 48)
    (rusage.size . 96)
    (taskinfo.size . 96)
    (taskinfo.vsize . 0)
    (taskinfo.rss . 8)
    (taskinfo.threadnum . 84)
    (CTL_KERN . 1)
    (KERN_PROC . 14)
    (KERN_PROC_ALL . 0)
    (KERN_PROC_PID . 1)
    (KERN_PROCARGS2 . 49)
    (PROC_PIDTASKINFO . 4)
    (loadavg.size . 24)
    (loadavg.fscale . 16)
    (xsw.size . 32)
    (xsw.total . 0)
    (xsw.avail . 8))
  "Apple's offsets, sizes and names of sysctl, as in darwin-proc-table.txt.")

(defun emacs-darwin-info--at (name)
  "Return the value of NAME in `emacs-darwin-info--abi'."
  (cdr (assq name emacs-darwin-info--abi)))

(defun emacs-darwin-info--unsigned (address offset bytes)
  "Return the little-endian number of BYTES bytes at ADDRESS plus OFFSET."
  (let ((value 0) (i bytes))
    (while (> i 0)
      (setq i (1- i)
            value (logior (ash value 8) (ptr-read-u8 address (+ offset i)))))
    value))

(defun emacs-darwin-info--signed (address offset bytes)
  "As `emacs-darwin-info--unsigned', in two's complement."
  (let ((value (emacs-darwin-info--unsigned address offset bytes)))
    (if (>= value (ash 1 (1- (* 8 bytes))))
        (- value (ash 1 (* 8 bytes)))
      value)))

(defun emacs-darwin-info--string (address offset limit)
  "Return the string at ADDRESS plus OFFSET that ends at a NUL or at LIMIT."
  (let ((bytes nil) (i 0) (byte 0))
    (while (and (< i limit)
                (/= 0 (setq byte (ptr-read-u8 address (+ offset i)))))
      (setq bytes (cons byte bytes) i (1+ i)))
    (decode-coding-string (apply #'unibyte-string (nreverse bytes)) 'utf-8-unix)))

(defun emacs-darwin-info--call (size function)
  "Call FUNCTION with the address of SIZE zeroed bytes; return its value."
  (let ((owner (nl-ffi-memory-allocate size)))
    (unwind-protect
        (funcall function (nl-ffi-memory-address owner))
      (nl-ffi-memory-release owner))))

(defun emacs-darwin-info--sysctl-name (name size function)
  "Read the sysctl NAME into SIZE bytes and call FUNCTION with their address.
Return nil when the system refuses."
  (let ((cname (nl-ffi-memory-cstring name)))
    (unwind-protect
        (emacs-darwin-info--call
         (+ size 8)
         (lambda (address)
           ;; The length word comes first, the value after it.
           (ptr-write-u64 address 0 size)
           (and (= 0 (syscall-direct 1001 (nl-ffi-memory-address cname)
                                     (+ address 8) address 0 0 0))
                (funcall function (+ address 8)))))
      (nl-ffi-memory-release cname))))

(defun emacs-darwin-info--sysctl (mib size function)
  "Read the sysctl MIB, a list of one to four numbers, into SIZE bytes.
Call FUNCTION with the address and the length of the answer, or return nil."
  (emacs-darwin-info--call
   (+ size 24)
   (lambda (address)
     ;; 16 bytes of names, the length word, then the value.
     (ptr-write-u64 address 0 (logior (car mib) (ash (or (nth 1 mib) 0) 32)))
     (ptr-write-u64 address 8 (logior (or (nth 2 mib) 0)
                                      (ash (or (nth 3 mib) 0) 32)))
     (ptr-write-u64 address 16 size)
     (and (= 0 (syscall-direct 1003 address (length mib) (+ address 24)
                               (+ address 16) 0 0))
          (funcall function (+ address 24) (ptr-read-u64 address 16))))))

(defun emacs-darwin-info-load-average ()
  "Return the three load averages as floats, or nil."
  (emacs-darwin-info--sysctl-name
   "vm.loadavg" (emacs-darwin-info--at 'loadavg.size)
   (lambda (address)
     (let ((scale (float (emacs-darwin-info--unsigned
                          address (emacs-darwin-info--at 'loadavg.fscale) 8))))
       (and (> scale 0)
            (list (/ (emacs-darwin-info--unsigned address 0 4) scale)
                  (/ (emacs-darwin-info--unsigned address 4 4) scale)
                  (/ (emacs-darwin-info--unsigned address 8 4) scale)))))))

(defun emacs-darwin-info--number (name)
  "Return the number that the sysctl NAME holds, or nil."
  (emacs-darwin-info--sysctl-name
   name 8 (lambda (address) (emacs-darwin-info--unsigned address 0 8))))

(defun emacs-darwin-info-memory ()
  "Return (TOTAL-RAM FREE-RAM TOTAL-SWAP FREE-SWAP) in KiB, or nil.
GNU Emacs 31 answers nil on macOS; this fills the four values in."
  (let ((total (emacs-darwin-info--number "hw.memsize"))
        (page (emacs-darwin-info--number "hw.pagesize"))
        (free (emacs-darwin-info--number "vm.page_free_count")))
    (and total page free
         (emacs-darwin-info--sysctl-name
          "vm.swapusage" (emacs-darwin-info--at 'xsw.size)
          (lambda (address)
            (list (/ total 1024)
                  (/ (* free page) 1024)
                  (/ (emacs-darwin-info--unsigned
                      address (emacs-darwin-info--at 'xsw.total) 8) 1024)
                  (/ (emacs-darwin-info--unsigned
                      address (emacs-darwin-info--at 'xsw.avail) 8) 1024)))))))

(defun emacs-darwin-info-processes ()
  "Return the numbers of all processes, in the order GNU Emacs lists them."
  ;; CTL_KERN, KERN_PROC, KERN_PROC_ALL: one struct kinfo_proc each.
  (emacs-darwin-info--sysctl
   (list (emacs-darwin-info--at 'CTL_KERN) (emacs-darwin-info--at 'KERN_PROC)
         (emacs-darwin-info--at 'KERN_PROC_ALL))
   (* (emacs-darwin-info--at 'kinfo.size) 8192)
   (lambda (address length)
     (let ((offset 0) (pids nil))
       (while (< offset length)
         (setq pids (cons (emacs-darwin-info--unsigned address (+ offset (emacs-darwin-info--at 'kinfo.pid)) 4)
                          pids)
               offset (+ offset (emacs-darwin-info--at 'kinfo.size))))
       pids))))

(defun emacs-darwin-info--time (nanoseconds)
  "Return NANOSECONDS as a Lisp time value."
  (cons nanoseconds 1000000000))

(defun emacs-darwin-info--command (pid)
  "Return the arguments of process PID joined by spaces, or nil."
  ;; CTL_KERN, KERN_PROCARGS2: argc, the program, NULs, then the arguments.
  (emacs-darwin-info--sysctl
   (list (emacs-darwin-info--at 'CTL_KERN) (emacs-darwin-info--at 'KERN_PROCARGS2) pid) 1048576
   (lambda (address length)
     (let ((argc (emacs-darwin-info--unsigned address 0 4))
           (i 4) (words nil))
       (while (and (< i length) (/= 0 (ptr-read-u8 address i)))
         (setq i (1+ i)))
       (while (and (< i length) (= 0 (ptr-read-u8 address i)))
         (setq i (1+ i)))
       (while (and (> argc 0) (< i length))
         (let ((word (emacs-darwin-info--string address i (- length i))))
           (setq words (cons word words)
                 i (+ i (string-bytes word) 1)
                 argc (1- argc))))
       (mapconcat #'identity (nreverse words) " ")))))

(defun emacs-darwin-info--kinfo (pid)
  "Return what the kinfo_proc of process PID says, as an alist, or nil."
  ;; CTL_KERN, KERN_PROC, KERN_PROC_PID.
  (emacs-darwin-info--sysctl
   (list (emacs-darwin-info--at 'CTL_KERN) (emacs-darwin-info--at 'KERN_PROC)
         (emacs-darwin-info--at 'KERN_PROC_PID) pid)
   (emacs-darwin-info--at 'kinfo.size)
   (lambda (a length)
     (and (>= length (emacs-darwin-info--at 'kinfo.size))
          (list
           (cons 'uid (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'kinfo.uid) 4))
           (cons 'gid (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'kinfo.svgid) 4))
           (cons 'comm (emacs-darwin-info--string a (emacs-darwin-info--at 'kinfo.comm) 16))
           (cons 'stat (ptr-read-u8 a (emacs-darwin-info--at 'kinfo.stat)))
           (cons 'ppid (emacs-darwin-info--signed a (emacs-darwin-info--at 'kinfo.ppid) 4))
           (cons 'pgrp (emacs-darwin-info--signed a (emacs-darwin-info--at 'kinfo.pgid) 4))
           (cons 'tpgid (emacs-darwin-info--signed a (emacs-darwin-info--at 'kinfo.tpgid) 4))
           (cons 'tdev (emacs-darwin-info--signed a (emacs-darwin-info--at 'kinfo.tdev) 4))
           (cons 'nice (emacs-darwin-info--signed a (emacs-darwin-info--at 'kinfo.nice) 1))
           (cons 'start (cons (+ (* (emacs-darwin-info--signed
                                  a (emacs-darwin-info--at 'kinfo.start-sec) 8)
                                 1000000)
                                 (emacs-darwin-info--signed
                                 a (emacs-darwin-info--at 'kinfo.start-usec) 4))
                              1000000)))))))

(defun emacs-darwin-info--path (pid)
  "Return the file that process PID runs, or nil."
  (emacs-darwin-info--call
   4096
   (lambda (address)
     (let ((length (syscall-direct 1004 pid address 4096 0 0 0)))
       (and (> length 0)
            (emacs-darwin-info--string address 0 length))))))

(defun emacs-darwin-info--usage (pid)
  "Return (USER-NS SYSTEM-NS PAGEINS) of process PID, or nil."
  ;; proc_pid_rusage, RUSAGE_INFO_V0.
  (emacs-darwin-info--call
   (emacs-darwin-info--at 'rusage.size)
   (lambda (a)
     (and (= 0 (syscall-direct 1005 pid 0 a 0 0 0))
          (list (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'rusage.user) 8)
                (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'rusage.system) 8)
                (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'rusage.pageins) 8))))))

(defun emacs-darwin-info--task (pid)
  "Return (VSIZE-KIB RSS-KIB THREADS) of process PID, or nil."
  ;; proc_pidinfo, PROC_PIDTASKINFO; it answers the size it filled.
  (emacs-darwin-info--call
   (emacs-darwin-info--at 'taskinfo.size)
   (lambda (a)
     (and (> (syscall-direct 1002 pid (emacs-darwin-info--at 'PROC_PIDTASKINFO) 0 a
                             (emacs-darwin-info--at 'taskinfo.size) 0)
             0)
          (list (/ (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'taskinfo.vsize) 8) 1024)
                (/ (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'taskinfo.rss) 8) 1024)
                (emacs-darwin-info--unsigned a (emacs-darwin-info--at 'taskinfo.threadnum) 4))))))

(defun emacs-darwin-info--ttyname (dev)
  "Name the terminal with device number DEV as devname(3) does, or nil.
A dev_t of macOS holds the major number in its top byte.  Only the console
\(major 0) and the pseudo terminals of /dev/ptmx (major 16) are named."
  (and dev (>= dev 0)
       (let ((major (ash dev -24))
             (minor (logand dev #xffffff)))
         (cond ((= major 16) (format "ttys%03d" minor))
               ((and (= major 0) (= minor 0)) "console")))))

(defun emacs-darwin-info-processors ()
  "Return the number of logical processors, or nil."
  (let ((n (emacs-darwin-info--number "hw.logicalcpu")))
    (and n (> n 0) n)))

(defun emacs-darwin-info-attributes (pid)
  "Return the attributes of process PID, as GNU Emacs on macOS does."
  (let ((info (emacs-darwin-info--kinfo pid))
        (attributes nil))
    (when info
      (let* ((value (lambda (key) (cdr (assq key info))))
             (uid (funcall value 'uid))
             (gid (funcall value 'gid))
             (user (and (fboundp 'user-login-name) (user-login-name uid)))
             (group (and (fboundp 'group-name) (group-name gid)))
             (path (emacs-darwin-info--path pid))
             (usage (emacs-darwin-info--usage pid))
             (task (emacs-darwin-info--task pid))
             (command (emacs-darwin-info--command pid))
             (add (lambda (key item)
                    (setq attributes (cons (cons key item) attributes)))))
        (funcall add 'euid uid)
        (when user (funcall add 'user user))
        (funcall add 'egid gid)
        (when group (funcall add 'group group))
        (funcall add 'comm (if path (file-name-nondirectory path)
                             (funcall value 'comm)))
        ;; SIDL, SRUN, SSLEEP, SSTOP, SZOMB are 1 to 5.
        (funcall add 'state (let ((n (funcall value 'stat)))
                              (if (<= 1 n 5)
                                  (substring "IRSTZ" (1- n) n)
                                "")))
        (funcall add 'ppid (funcall value 'ppid))
        (funcall add 'pgrp (funcall value 'pgrp))
        (let ((tty (emacs-darwin-info--ttyname (funcall value 'tdev))))
          (when tty (funcall add 'ttname tty)))
        (funcall add 'tpgid (funcall value 'tpgid))
        (when usage
          (let ((user-ns (car usage)) (system-ns (nth 1 usage)))
            (funcall add 'utime (emacs-darwin-info--time user-ns))
            (funcall add 'stime (emacs-darwin-info--time system-ns))
            (funcall add 'time (emacs-darwin-info--time (+ user-ns system-ns)))
            (funcall add 'majflt (nth 2 usage))))
        (funcall add 'nice (funcall value 'nice))
        (let ((start (funcall value 'start)))
          (funcall add 'start start)
          (funcall add 'etime (time-subtract (time-convert nil 1000000) start)))
        (when task
          (funcall add 'vsize (car task))
          (funcall add 'rss (nth 1 task))
          (funcall add 'thcount (nth 2 task)))
        (when command (funcall add 'args command))))
    attributes))

(provide 'emacs-darwin-info)
;;; emacs-darwin-info.el ends here
