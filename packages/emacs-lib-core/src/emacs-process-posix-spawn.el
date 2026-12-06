;;; emacs-process-posix-spawn.el --- Linux PTY spawn reference -*- lexical-binding: t; -*-

(require 'emacs-process-posix-signals)

(defvar emacs-process-posix--spawn-memory nil
  "External memory owners for the current spawn operation.")

(defvar emacs-process-posix--spawn-arena nil
  "Current external scratch mapping: address, capacity and used bytes.")
(defvar emacs-process-posix--pending-memory-releases nil
  "Owners whose release failed; retry them at the next spawn.")

(defun emacs-process-posix--release-memory (owners)
  "Try every release in OWNERS without replacing the spawn result or error."
  (dolist (owner owners)
    (condition-case nil
        (nl-ffi-memory-release owner)
      (error (push owner emacs-process-posix--pending-memory-releases)))))

(defun emacs-process-posix--retry-memory-releases ()
  (let ((owners emacs-process-posix--pending-memory-releases))
    (setq emacs-process-posix--pending-memory-releases nil)
    (emacs-process-posix--release-memory owners)))

(defun emacs-process-posix--allocate (byte-count)
  "Allocate aligned scratch outside GC for the current spawn operation.
Pack small buffers into page-sized mappings instead of mapping every argv
or environment string separately.  The dynamic owner list bounds lifetime."
  (let ((size (* 8 (/ (+ byte-count 7) 8))))
    (unless (and emacs-process-posix--spawn-arena
                 (<= (+ (aref emacs-process-posix--spawn-arena 2) size)
                     (aref emacs-process-posix--spawn-arena 1)))
      (require 'nl-ffi-memory)
      (let* ((capacity (max 4096 size))
             (owner (nl-ffi-memory-allocate capacity)))
        (push owner emacs-process-posix--spawn-memory)
        (setq emacs-process-posix--spawn-arena
              (vector (nl-ffi-memory-address owner) capacity 0))))
    (let ((pointer (+ (aref emacs-process-posix--spawn-arena 0)
                      (aref emacs-process-posix--spawn-arena 2))))
      (aset emacs-process-posix--spawn-arena 2
            (+ (aref emacs-process-posix--spawn-arena 2) size))
      pointer)))

(defun emacs-process-posix--cstring (text &optional coding)
  (let* ((bytes (encode-coding-string text (or coding 'utf-8-unix) t))
         (pointer (emacs-process-posix--allocate (1+ (length bytes)))))
    ;; Use the existing raw bulk-copy primitive on standalone readers.  The
    ;; fallback supports readers with only the original byte primitives.
    (if (fboundp 'ptr-write-bytes)
        (ptr-write-bytes pointer bytes)
      (let ((offset 0))
        (dolist (byte (string-to-list bytes))
          (ptr-write-u8 pointer offset byte)
          (setq offset (1+ offset)))))
    (ptr-write-u8 pointer (length bytes) 0)
    pointer))

(defun emacs-process-posix--string-vector (strings)
  (let ((pointer (emacs-process-posix--allocate (* 8 (1+ (length strings))))) (offset 0))
    (dolist (text strings)
      (ptr-write-u64 pointer offset (emacs-process-posix--cstring text))
      (setq offset (+ offset 8)))
    (ptr-write-u64 pointer offset 0)
    pointer))

(defun emacs-process-posix--cwd-pointer (directory)
  (and directory
       (emacs-process-posix--cstring
        directory (or file-name-coding-system default-file-name-coding-system))))

(defun emacs-process-posix--child-chdir (directory)
  ;; GNU callproc.c's child_setup exits with EXIT_CANCELED if chdir fails
  ;; after the directory has been checked in the parent.
  (when (and directory (< (syscall-direct 80 directory 0 0 0 0 0) 0))
    (syscall-direct 60 125 0 0 0 0 0)))

(defun emacs-process-posix--environment (directory)
  "Build the child environment, correcting an existing PWD for DIRECTORY."
  (if (not directory)
      process-environment
    (let ((pwd (getenv "PWD"))
          (entries process-environment)
          environment)
      (while (and (consp entries) (stringp (car entries)))
        (let ((entry (pop entries)))
          (unless (or (equal entry "PWD") (string-prefix-p "PWD=" entry))
            (push entry environment))))
      (when pwd
        (push (concat "PWD=" (directory-file-name directory)) environment))
      (nreverse environment))))

(defvar emacs-process-posix--pipe-environment nil
  "Snapshot of the last pipe environment and its UTF-8 serialization.")

(defun emacs-process-posix--pipe-envp (directory)
  "Marshal the environment for DIRECTORY into the current spawn arena."
  (if (not (fboundp 'ptr-write-bytes))
      (emacs-process-posix--string-vector
       (emacs-process-posix--environment directory))
    (unless (and emacs-process-posix--pipe-environment
                 (equal directory (aref emacs-process-posix--pipe-environment 0))
                 (equal process-environment
                        (aref emacs-process-posix--pipe-environment 1)))
      (let ((seen (make-hash-table :test 'equal))
            (offset 0)
            encoded offsets)
        (dolist (entry (emacs-process-posix--environment directory))
          ;; A bare name unsets it, and the first occurrence wins. Do not
          ;; rely on the child program to interpret duplicate envp entries.
          (when (stringp entry)
            (let* ((separator (string-search "=" entry))
                   (name (if separator (substring entry 0 separator) entry)))
              (unless (gethash name seen)
                (puthash name t seen)
                (when separator
                  (let ((bytes (encode-coding-string entry 'utf-8-unix t)))
                    (push bytes encoded)
                    (push offset offsets)
                    (setq offset (+ offset (length bytes) 1))))))))
        (setq emacs-process-posix--pipe-environment
              (vector (and directory (copy-sequence directory))
                      (mapcar (lambda (entry)
                                (if (stringp entry) (copy-sequence entry) entry))
                              process-environment)
                      (concat (mapconcat #'identity (nreverse encoded) "\0") "\0")
                      (nreverse offsets)))))
    (let* ((bytes (aref emacs-process-posix--pipe-environment 2))
           (offsets (aref emacs-process-posix--pipe-environment 3))
           (storage (emacs-process-posix--allocate (length bytes)))
           (envp (emacs-process-posix--allocate (* 8 (1+ (length offsets)))))
           (slot 0))
      (ptr-write-bytes storage bytes)
      (dolist (offset offsets)
        (ptr-write-u64 envp slot (+ storage offset))
        (setq slot (+ slot 8)))
      (ptr-write-u64 envp slot 0)
      envp)))

(defun emacs-process-posix--libc-symbols (names)
  "Resolve libc NAMES using the current spawn arena for all C strings."
  (ignore-errors
    (let ((lib (nl-ffi-call "dlopen" (emacs-process-posix--cstring "libc.so.6") 2)))
      (when (and (integerp lib) (> lib 0))
        (let ((addresses
               (mapcar (lambda (name)
                         (nl-ffi-call "dlsym" lib (emacs-process-posix--cstring name)))
                       names)))
          (unless (memq 0 addresses) (vconcat addresses)))))))

(defvar emacs-process-posix--pipe-symbols nil
  "Pipe spawn functions resolved for the current cold-boot environment.")

(defun emacs-process-posix--libc-pipe (path argv envp cwd input output error-output session
                                              &optional tty)
  "Launch a child with the supplied descriptors, optionally in a new SESSION.
TTY is a slave path to open as the controlling terminal after setsid."
  (when (and (string-prefix-p "x86_64" system-configuration)
             (fboundp 'ptr-call) (boundp 'nelisp--initial-environment)
             (or tty (and (>= input 3) (>= output 3)))
             (or (and tty (= error-output 0)) (>= error-output 3)))
    (unless (eq (car emacs-process-posix--pipe-symbols) nelisp--initial-environment)
      (setq emacs-process-posix--pipe-symbols
            (cons nelisp--initial-environment
                  (emacs-process-posix--libc-symbols
                   '("posix_spawn" "posix_spawn_file_actions_init"
                     "posix_spawn_file_actions_destroy"
                     "posix_spawn_file_actions_adddup2"
                     "posix_spawn_file_actions_addchdir_np"
                     "posix_spawnattr_init" "posix_spawnattr_destroy"
                     "posix_spawnattr_setflags" "posix_spawnattr_setsigmask"
                     "posix_spawn_file_actions_addopen")))))
    (when-let* ((fn (cdr emacs-process-posix--pipe-symbols)))
      (let ((pid (emacs-process-posix--allocate 8))
            ;; Aligned storage for the glibc x86-64 spawn structs.
            (actions (emacs-process-posix--allocate 80))
            (attrs (emacs-process-posix--allocate 512))
            ;; Allocate from zero-initialized anonymous memory.
            (mask (emacs-process-posix--allocate 128)))
        (when (= 0 (ptr-call (aref fn 1) actions 0 0 0 0 0))
          (unwind-protect
              (when (= 0 (ptr-call (aref fn 5) attrs 0 0 0 0 0))
                (unwind-protect
                    (when (and (= 0 (ptr-call (aref fn 7) attrs (if session #x88 #x08)
                                           0 0 0 0))
                               (= 0 (ptr-call (aref fn 8) attrs mask 0 0 0 0))
                               (if tty
                                   (= 0 (ptr-call (aref fn 9) actions 0 tty 2 0 0))
                                 (= 0 (ptr-call (aref fn 3) actions input 0 0 0 0)))
                               (= 0 (ptr-call (aref fn 3) actions (if tty 0 output) 1 0 0 0))
                               (= 0 (ptr-call (aref fn 3) actions error-output 2 0 0 0))
                               (or (null cwd)
                                   (= 0 (ptr-call (aref fn 4) actions cwd 0 0 0 0)))
                               (= 0 (ptr-call (aref fn 0) pid path actions attrs argv envp)))
                      (ptr-read-u32 pid 0))
                  (ptr-call (aref fn 6) attrs 0 0 0 0 0)))
            (ptr-call (aref fn 2) actions 0 0 0 0 0)))))))

(defun emacs-process-posix--configure-tty (slave word)
  "Disable output conversion and echo in the slave's termios."
  (when (zerop (syscall-direct 16 slave #x5401 word 0 0 0))
    (ptr-write-u64 word 0 (logand (ptr-read-u64 word 0) (lognot #x400000000)))
    (ptr-write-u64 word 8 (logand (ptr-read-u64 word 8) (lognot #x800000000)))
    (zerop (syscall-direct 16 slave #x5402 word 0 0 0))))

(defun emacs-process-posix--clear-signal-mask (scratch)
  "Reset the inherited Linux signal mask in a raw fork child."
  (ptr-write-u64 scratch 0 0)
  (syscall-direct 14 2 scratch 0 8 0 0))

(defun emacs-process-posix-spawn-pty (command &optional separate-stderr directory)
  "Create a controlling PTY using the existing raw OS primitives."
  (unless (eq system-type 'gnu/linux) (error "PTY spawn is qualified only on Linux"))
  (emacs-process-posix--retry-memory-releases)
  (let ((emacs-process-posix--spawn-memory nil)
        (emacs-process-posix--spawn-arena nil)
        (master -1) (input -1) (handed-off nil)
        (error-read -1) (error-write -1))
    (unwind-protect
      (progn
        (when separate-stderr
          (let ((word (emacs-process-posix--allocate 8)))
            (unless (= (syscall-direct 293 word #x80000 0 0 0 0) 0)
              (error "Cannot create stderr pipe"))
            (let ((pair (ptr-read-u64 word 0)))
              (setq error-read (logand pair #xffffffff) error-write (ash pair -32)))))
      (let* ((_master (setq master (syscall-direct 257 -100 (emacs-process-posix--cstring "/dev/ptmx") #x80102 0 0 0)))
             (word (emacs-process-posix--allocate 64)) (pid -1)
             (argv (emacs-process-posix--string-vector command))
             (path (ptr-read-u64 argv 0))
             (cwd (emacs-process-posix--cwd-pointer directory))
             (envp (emacs-process-posix--pipe-envp directory)))
        (when (< master 0) (error "Cannot open PTY master"))
        (ptr-write-u64 word 0 0)
        (unless (= (syscall-direct 16 master #x40045431 word 0 0 0) 0)
          (error "Cannot unlock PTY"))
        (unless (= (syscall-direct 16 master #x80045430 word 0 0 0) 0)
          (error "Cannot query PTY slave"))
        (let* ((slave-name (format "/dev/pts/%d" (ptr-read-u64 word 0)))
               (slave-path (emacs-process-posix--cstring slave-name)))
          (setq input (syscall-direct 72 master 1030 3 0 0 0))
          (when (< input 0)
            (error "Cannot duplicate PTY master"))
          (let ((slave (syscall-direct 257 -100 slave-path #x80102 0 0 0)))
            (when (>= slave 0)
              (unwind-protect
                  (when (emacs-process-posix--configure-tty slave word)
                    ;; The addopen action follows SETSID, so opening without
                    ;; O_NOCTTY acquires the slave as the controlling tty.
                    (setq pid (or (emacs-process-posix--libc-pipe
                                   path argv envp cwd 0 0
                                   (if separate-stderr error-write 0) t slave-path)
                                  -1)))
                (syscall-direct 3 slave 0 0 0 0 0))))
          (when (< pid 0)
            (setq pid (syscall-direct 57 0 0 0 0 0 0)))
          (cond
           ((< pid 0)
            (error "Cannot fork PTY child"))
           ((= pid 0)
            (syscall-direct 3 master 0 0 0 0 0)
            (syscall-direct 3 input 0 0 0 0 0)
            (when (>= error-read 0) (syscall-direct 3 error-read 0 0 0 0 0))
            (if (< (syscall-direct 112 0 0 0 0 0 0) 0)
                (syscall-direct 60 127 0 0 0 0 0))
            (let ((slave (syscall-direct 257 -100 slave-path 2 0 0 0)))
              (when (< slave 0) (syscall-direct 60 127 0 0 0 0 0))
              (syscall-direct 16 slave #x540e 0 0 0 0)
              (unless (emacs-process-posix--configure-tty slave word)
                (syscall-direct 60 127 0 0 0 0 0))
              (dolist (fd '(0 1)) (syscall-direct 33 slave fd 0 0 0 0))
              (syscall-direct 33 (if separate-stderr error-write slave) 2 0 0 0 0)
              (when (> error-write 2) (syscall-direct 3 error-write 0 0 0 0 0))
              (when (> slave 2) (syscall-direct 3 slave 0 0 0 0 0))
              (emacs-process-posix--child-chdir cwd)
              (emacs-process-posix--clear-signal-mask word)
              (syscall-direct 59 path argv envp 0 0 0)
              (syscall-direct 60 127 0 0 0 0 0)))
           (t
            (syscall-direct 72 master 4 2048 0 0 0)
            (let ((process (vector 1886547811 pid master 0 0 input)))
              (emacs-process--native-set-metadata process :pty-master master)
              (emacs-process--native-set-metadata process :tty-name slave-name)
              (when separate-stderr
                (syscall-direct 3 error-write 0 0 0 0 0)
                (setq error-write -1)
                (syscall-direct 72 error-read 4 2048 0 0 0)
                (emacs-process--native-set-metadata process :stderr-fd error-read))
              (setq handed-off t)
              process))))))
      (unless handed-off
        (when (>= input 0) (syscall-direct 3 input 0 0 0 0 0))
        (when (>= master 0) (syscall-direct 3 master 0 0 0 0 0)))
      (when (>= error-write 0) (syscall-direct 3 error-write 0 0 0 0 0))
      (when (and (not handed-off) (>= error-read 0))
        (syscall-direct 3 error-read 0 0 0 0 0))
      ;; MAP_PRIVATE mappings remain valid in the child until exec/exit.
      ;; The parent releases every scratch/string owner, including errors.
      (emacs-process-posix--release-memory emacs-process-posix--spawn-memory))))

(defun emacs-process-posix-spawn-pipe (command &optional separate-stderr directory)
  "Spawn a pipe child in its own session, matching GNU's child setup."
  (emacs-process-posix--retry-memory-releases)
  (let ((emacs-process-posix--spawn-memory nil)
        (emacs-process-posix--spawn-arena nil)
        (error-read -1) (error-write -1) (handed-off nil))
    ;; pipe2 sets O_CLOEXEC so posix_spawn only needs the three dup2 actions.
    (unwind-protect
      (progn
        (when separate-stderr
          (let ((word (emacs-process-posix--allocate 8)))
            (unless (= (syscall-direct 293 word #x80000 0 0 0 0) 0)
              (error "Cannot create stderr pipe"))
            (let ((pair (ptr-read-u64 word 0)))
              (setq error-read (logand pair #xffffffff) error-write (ash pair -32)))))
      (let* ((out (emacs-process-posix--allocate 8)) (in (emacs-process-posix--allocate 8))
             (argv (emacs-process-posix--string-vector command))
             (path (ptr-read-u64 argv 0))
             (cwd (emacs-process-posix--cwd-pointer directory))
             (envp (emacs-process-posix--pipe-envp directory)))
        (unless (= (syscall-direct 293 out #x80000 0 0 0 0) 0) (error "Cannot create output pipe"))
        (let* ((pair (ptr-read-u64 out 0))
               (readfd (logand pair #xffffffff)) (writefd (ash pair -32)))
          (unless (= (syscall-direct 293 in #x80000 0 0 0 0) 0)
            (syscall-direct 3 readfd 0 0 0 0 0)
            (syscall-direct 3 writefd 0 0 0 0 0)
            (error "Cannot create input pipe"))
          (let* ((pair (ptr-read-u64 in 0))
                 (child-input (logand pair #xffffffff)) (parent-input (ash pair -32))
                 (pid (or (emacs-process-posix--libc-pipe
                           path argv envp cwd child-input writefd
                           (if separate-stderr error-write writefd) t)
                          (syscall-direct 57 0 0 0 0 0 0))))
            (cond
             ((< pid 0)
              (dolist (fd (list readfd writefd child-input parent-input))
                (syscall-direct 3 fd 0 0 0 0 0))
              (error "Cannot fork pipe child"))
             ((= pid 0)
              (syscall-direct 3 readfd 0 0 0 0 0)
              (syscall-direct 3 parent-input 0 0 0 0 0)
              (when (>= error-read 0) (syscall-direct 3 error-read 0 0 0 0 0))
              (when (< (syscall-direct 112 0 0 0 0 0 0) 0)
                (syscall-direct 60 127 0 0 0 0 0))
              (syscall-direct 33 child-input 0 0 0 0 0)
              (syscall-direct 33 writefd 1 0 0 0 0)
              (syscall-direct 33 (if separate-stderr error-write writefd) 2 0 0 0 0)
              (when (> error-write 2) (syscall-direct 3 error-write 0 0 0 0 0))
              (syscall-direct 3 child-input 0 0 0 0 0)
              (syscall-direct 3 writefd 0 0 0 0 0)
              (emacs-process-posix--child-chdir cwd)
              (emacs-process-posix--clear-signal-mask out)
              (syscall-direct 59 path argv envp 0 0 0)
              (syscall-direct 60 127 0 0 0 0 0))
             (t
              (syscall-direct 3 child-input 0 0 0 0 0)
              (syscall-direct 3 writefd 0 0 0 0 0)
              (syscall-direct 72 readfd 4 2048 0 0 0)
              (let ((process (vector 1886547811 pid readfd 0 0 parent-input)))
                (when separate-stderr
                  (syscall-direct 3 error-write 0 0 0 0 0)
                  (setq error-write -1)
                  (syscall-direct 72 error-read 4 2048 0 0 0)
                  (emacs-process--native-set-metadata process :stderr-fd error-read))
                (setq handed-off t)
                process)))))))
      (when (>= error-write 0) (syscall-direct 3 error-write 0 0 0 0 0))
      (when (and (not handed-off) (>= error-read 0))
        (syscall-direct 3 error-read 0 0 0 0 0))
      ;; MAP_PRIVATE mappings remain valid in the child until exec/exit.
      ;; The parent releases every scratch/string owner, including errors.
      (emacs-process-posix--release-memory emacs-process-posix--spawn-memory))))

(defun emacs-process-posix--above-stdio (fd)
  "Keep FD clear of the child's stdin, stdout and stderr targets."
  (if (>= fd 3)
      fd
    ;; F_DUPFD_CLOEXEC also keeps the raw fork fallback safe when a
    ;; standard descriptor was closed before we opened our inputs.
    (let ((copy (syscall-direct 72 fd 1030 3 0 0 0)))
      (syscall-direct 3 fd 0 0 0 0 0)
      (if (>= copy 0) copy (error "Cannot duplicate process descriptor")))))

(defun emacs-process-posix--open (file flags operation)
  "Open FILE with FLAGS and close-on-exec, or signal a file error."
  (let ((fd (syscall-direct
             2 (emacs-process-posix--cwd-pointer file) (logior flags #x80000)
             #o666 0 0 0)))
    (if (>= fd 0)
        (emacs-process-posix--above-stdio fd)
      (let ((failure (pcase fd
                       (-2 '(file-missing "No such file or directory"))
                       (-13 '(permission-denied "Permission denied"))
                       (-20 '(file-error "Not a directory"))
                       (-21 '(file-error "Is a directory"))
                       (_ (list 'file-error (format "OS error %d" (- fd)))))))
        (signal (car failure) (list operation (cadr failure) file))))))

(defun emacs-process-posix-spawn-redirected (program args directory infile stdout stderr
                                                    &optional wait)
  "Start PROGRAM with ARGS in DIRECTORY and return its process vector.
With WAIT, block for its status instead.  WAIT requires no output pipe.
INFILE defaults to /dev/null.  STDOUT is a filename, t for a blocking
capture pipe, or nil to discard.  STDERR is a filename, t to merge, or
nil to discard.  Both filenames must already be resolved."
  (emacs-process-posix--retry-memory-releases)
  (let ((emacs-process-posix--spawn-memory nil)
        (emacs-process-posix--spawn-arena nil)
        (input -1) (reader -1) (writer -1) (error-fd -1) (started nil))
    (unwind-protect
        (progn
          ;; O_RDWR also permits reusing /dev/null for discarded output.
          (setq input (emacs-process-posix--open (or infile "/dev/null")
                                                 (if infile 0 2)
                                                 "Opening process input file"))
          (cond
           ((eq stdout t)
            (let ((pipe (emacs-process-posix--allocate 8)))
              (unless (zerop (syscall-direct 293 pipe #x80000 0 0 0 0))
                (error "Cannot create process output pipe"))
              (let ((fds (ptr-read-u64 pipe 0)))
                (setq reader (logand fds #xffffffff) writer (ash fds -32))
                (when (< reader 3)
                  (let ((fd reader))
                    (setq reader -1)
                    (setq reader (emacs-process-posix--above-stdio fd))))
                (when (< writer 3)
                  (let ((fd writer))
                    (setq writer -1)
                    (setq writer (emacs-process-posix--above-stdio fd)))))))
           ((stringp stdout)
            ;; O_WRONLY | O_CREAT | O_TRUNC.
            (setq writer (emacs-process-posix--open stdout #x241
                                                    "Opening process output file")))
           ((not infile) (setq writer input))
           (t (setq writer (emacs-process-posix--open "/dev/null" 1
                                                       "Opening process output file"))))
          (setq error-fd
                (cond ((eq stderr t) writer)
                      ((stringp stderr)
                       (emacs-process-posix--open stderr #x241 "Opening process stderr file"))
                      ((not infile) input)
                      ((not stdout) writer)
                      (t (emacs-process-posix--open "/dev/null" 1 "Opening process stderr file"))))
          (let* ((argv (emacs-process-posix--string-vector (cons program args)))
                 (path (ptr-read-u64 argv 0))
                 (cwd (emacs-process-posix--cwd-pointer directory))
                 (envp (emacs-process-posix--pipe-envp directory))
                 (mask (emacs-process-posix--allocate 8))
                 (pid (or (emacs-process-posix--libc-pipe
                           path argv envp cwd input writer error-fd nil)
                          (syscall-direct 57 0 0 0 0 0 0))))
            (cond
             ((< pid 0) (error "Cannot fork process"))
             ((= pid 0)
              (emacs-process-posix--child-chdir cwd)
              (syscall-direct 33 input 0 0 0 0 0)
              (syscall-direct 33 writer 1 0 0 0 0)
              (syscall-direct 33 error-fd 2 0 0 0 0)
              (emacs-process-posix--clear-signal-mask mask)
              (syscall-direct 59 path argv envp 0 0 0)
              (syscall-direct 60 127 0 0 0 0 0))
             (wait (emacs-process-posix--wait-exit pid mask))
             (t
              (setq started t)
              (vector 1886547811 pid reader 0 0 -1)))))
      (when (and (>= error-fd 0) (/= error-fd writer) (/= error-fd input))
        (syscall-direct 3 error-fd 0 0 0 0 0))
      (when (and (>= writer 0) (/= writer input))
        (syscall-direct 3 writer 0 0 0 0 0))
      (when (>= input 0) (syscall-direct 3 input 0 0 0 0 0))
      (when (and (not started) (>= reader 0))
        (syscall-direct 3 reader 0 0 0 0 0))
      (emacs-process-posix--release-memory emacs-process-posix--spawn-memory))))

(defun emacs-process-posix--wait-exit (pid &optional status)
  "Wait in the kernel for PID, retrying only on EINTR.
Use STATUS as a wait-status pointer if the spawn arena is still live."
  (if (not status)
      (let ((emacs-process-posix--spawn-memory nil)
            (emacs-process-posix--spawn-arena nil))
        (unwind-protect
            (emacs-process-posix--wait-exit pid (emacs-process-posix--allocate 8))
          (emacs-process-posix--release-memory emacs-process-posix--spawn-memory)))
    (let ((waited -4))
      (while (= waited -4)
        (setq waited (syscall-direct 61 pid status 0 0 0 0)))
      (if (< waited 0)
          1
        (let* ((word (ptr-read-u32 status 0))
               (number (logand word 127)))
          (if (zerop number)
              (logand (ash word -8) 255)
            (require 'emacs-network-ffi)
            (require 'nl-ffi)
            (ffi:library emacs-network-ffi-libc-path)
            (let ((pointer (nl-ffi--invoke 'emacs-process-signal-message
                                          "strsignal" '(:sint32) :pointer
                                          (list number))))
              (if (and (integerp pointer) (> pointer 0))
                  (nl-ffi-get-string pointer)
                (format "Signal %d" number)))))))))

(provide 'emacs-process-posix-spawn)
