;;; emacs-cc-census-process-w301.el --- Descriptor, mutex and process queries  -*- lexical-binding: t; -*-

;; File descriptors belong to the runtime, rather than to a buffer.
(defvar emacs-cc-census-process-w301--fds nil)

(defun emacs-cc-census-process-w301--dbus-error (filename)
  "Signal the D-Bus error for a file that could not be opened."
  (unless (get 'dbus-error 'error-conditions)
    (define-error 'dbus-error "D-Bus error"))
  (signal 'dbus-error (list "Cannot open file" filename)))

(unless (fboundp 'dbus--fd-open)
  (defun dbus--fd-open (filename)
    "Open FILENAME read-only, reusing an already registered descriptor."
    (unless (stringp filename)
      (signal 'wrong-type-argument (list 'stringp filename)))
    (let* ((filename (expand-file-name filename))
           (registered (rassoc filename emacs-cc-census-process-w301--fds)))
      (if registered
          (car registered)
        ;; The standalone's path syscall accepts a NUL-terminated filename.
        ;; Linux open(2), O_RDONLY | O_CLOEXEC, with no creation mode.
        (let ((fd (nelisp--syscall-path-int 2 filename #o2000000)))
          (when (<= fd 0)
            (emacs-cc-census-process-w301--dbus-error filename))
          (setq emacs-cc-census-process-w301--fds
                (cons (cons fd filename) emacs-cc-census-process-w301--fds))
          fd)))))

(unless (fboundp 'dbus--fd-close)
  (defun dbus--fd-close (fd)
    "Close registered descriptor FD, returning whether closing succeeded."
    (unless (integerp fd)
      (signal 'wrong-type-argument (list 'fixnump fd)))
    (let ((registered (assq fd emacs-cc-census-process-w301--fds)))
      (when registered
        (setq emacs-cc-census-process-w301--fds
              (delq registered emacs-cc-census-process-w301--fds))
        (= (syscall-direct 3 fd 0 0 0 0 0) 0)))))

(unless (fboundp 'dbus--registered-fds)
  (defun dbus--registered-fds ()
    "Return an alist of open D-Bus descriptors and their filenames.
The list and each association are copied, protecting the registry."
    (let ((fds emacs-cc-census-process-w301--fds) (result nil))
      (while fds
        (setq result (cons (cons (caar fds) (cdar fds)) result)
              fds (cdr fds)))
      (nreverse result))))

(defun emacs-cc-census-process-w301--check-mutex (mutex)
  "Validate the fallback mutex object MUTEX."
  (unless (mutexp mutex)
    (signal 'wrong-type-argument (list 'mutexp mutex))))

(unless (fboundp 'mutex-lock)
  (defun mutex-lock (mutex)
    "Acquire MUTEX recursively for the current thread."
    (emacs-cc-census-process-w301--check-mutex mutex)
    ;; The fallback thread implementation runs synchronously.  Slot 2,
    ;; initially nil, holds (OWNER . RECURSION-COUNT) while locked.
    (let ((state (aref mutex 2)) (thread (current-thread)))
      (cond
       ((null state) (aset mutex 2 (cons thread 1)))
       ((eq (car state) thread) (setcdr state (1+ (cdr state))))
       (t (signal 'nelisp-unsupported-primitive (list 'mutex-lock)))))
    nil))

(unless (fboundp 'mutex-unlock)
  (defun mutex-unlock (mutex)
    "Release one acquisition of MUTEX by the current thread."
    (emacs-cc-census-process-w301--check-mutex mutex)
    (let ((state (aref mutex 2)))
      (unless (and state (eq (car state) (current-thread)))
        (signal 'error (list "Cannot unlock mutex owned by another thread")))
      (if (= (cdr state) 1)
          (aset mutex 2 nil)
        (setcdr state (1- (cdr state)))))
    nil))

(defun emacs-cc-census-process-w301--read-file (filename)
  "Read FILENAME without decoding, or return nil if it is unavailable."
  (condition-case nil
      (with-temp-buffer
        (set-buffer-multibyte nil)
        (insert-file-contents-literally filename)
        (buffer-string))
    ((file-error file-missing) nil)))

(defun emacs-cc-census-process-w301--command-line (text comm)
  "Format /proc command line TEXT with GNU's whitespace escaping."
  (let ((end (length text)) (index 0) (pieces nil))
    (while (and (> end 0) (= (aref text (1- end)) 0))
      (setq end (1- end)))
    (if (= end 0)
        (concat "[" comm "]")
      (while (< index end)
        (let ((char (aref text index)))
          (when (or (memq char '(9 10 11 12 13 32)) (= char 92))
            (setq pieces (cons "\\" pieces)))
          (setq pieces (cons (char-to-string (if (= char 0) 32 char)) pieces)))
        (setq index (1+ index)))
      (apply #'concat (nreverse pieces)))))

(defun emacs-cc-census-process-w301--ttyname (rdev)
  "Name the terminal with device number RDEV, after sysdep.c procfs_ttyname."
  (let ((major (logand (ash rdev -8) #xfff))
        (minor (logior (logand rdev #xff) (logand (ash rdev -12) #xfff00)))
        (lines (split-string (or (emacs-cc-census-process-w301--read-file
                                  "/proc/tty/drivers")
                                 "")
                             "\n" t))
        (name ""))
    (while lines
      (let ((fields (split-string (car lines) "[ \t]+" t)))
        (setq lines (cdr lines))
        (when (and (>= (length fields) 4)
                   (= (string-to-number (nth 2 fields)) major))
          (let* ((range (split-string (nth 3 fields) "-"))
                 (low (string-to-number (car range)))
                 (high (if (cdr range) (string-to-number (nth 1 range)) low)))
            (when (and (>= minor low) (<= minor high))
              (setq name (concat (nth 1 fields) (number-to-string minor))
                    lines nil))))))
    name))

(defun emacs-cc-census-process-w301--number (file regexp default)
  "Return the number REGEXP captures in FILE, or DEFAULT."
  (let ((text (emacs-cc-census-process-w301--read-file file)))
    (if (and text (string-match regexp text))
        (string-to-number (match-string 1 text))
      default)))

(defun emacs-cc-census-process-w301--linux-attributes (pid)
  "Read Linux procfs attributes of PID, after sysdep.c system_process_attributes."
  (let* ((directory (concat "/proc/" (number-to-string pid)))
         (owner (file-attributes directory 'integer))
         (attrs nil))
    (when owner
      (let* ((uid (file-attribute-user-id owner))
             (gid (file-attribute-group-id owner))
             (user (user-login-name uid))
             (group (and (fboundp 'group-name) (group-name gid)))
             (stat (emacs-cc-census-process-w301--read-file
                    (concat directory "/stat")))
             (comm "???"))
        (push (cons 'euid uid) attrs)
        (when user (push (cons 'user user) attrs))
        (push (cons 'egid gid) attrs)
        (when group (push (cons 'group group) attrs))
        ;; A command name can contain spaces and parentheses.  The final
        ;; closing parenthesis separates it from the numeric fields.
        (when stat
          (let ((open (string-match "(" stat))
                (close (1- (length stat))))
            (while (and (> close 0) (/= (aref stat close) 41))
              (setq close (1- close)))
            (when (and open (> close open))
              (setq comm (substring stat (1+ open) close))
              (push (cons 'comm (decode-coding-string comm 'utf-8)) attrs)
              (let ((fields (vconcat (split-string
                                      (substring stat (+ close 2))
                                      "[ \t\n]+" t))))
                (when (>= (length fields) 22)
                  (let* ((field (lambda (i) (string-to-number (aref fields i))))
                         (hz 100)
                         (utime (funcall field 11))
                         (stime (funcall field 12))
                         (cutime (funcall field 13))
                         (cstime (funcall field 14))
                         (start (funcall field 19))
                         (jiffies (lambda (ticks)
                                    (time-convert (cons ticks hz) 'list)))
                         (rss (* 4 (funcall field 21))))
                    (push (cons 'state (aref fields 0)) attrs)
                    (push (cons 'ppid (funcall field 1)) attrs)
                    (push (cons 'pgrp (funcall field 2)) attrs)
                    (push (cons 'sess (funcall field 3)) attrs)
                    (push (cons 'ttname (emacs-cc-census-process-w301--ttyname
                                         (funcall field 4)))
                          attrs)
                    (push (cons 'tpgid (funcall field 5)) attrs)
                    (push (cons 'minflt (funcall field 7)) attrs)
                    (push (cons 'majflt (funcall field 9)) attrs)
                    (push (cons 'cminflt (funcall field 8)) attrs)
                    (push (cons 'cmajflt (funcall field 10)) attrs)
                    (push (cons 'utime (funcall jiffies utime)) attrs)
                    (push (cons 'stime (funcall jiffies stime)) attrs)
                    (push (cons 'time (funcall jiffies (+ utime stime))) attrs)
                    (push (cons 'cutime (funcall jiffies cutime)) attrs)
                    (push (cons 'cstime (funcall jiffies cstime)) attrs)
                    (push (cons 'ctime (funcall jiffies (+ cutime cstime))) attrs)
                    (let ((uptime (emacs-cc-census-process-w301--number
                                   "/proc/uptime" "\\`\\([0-9.]+\\)" nil)))
                      (when uptime
                        (let* ((elapsed (- uptime (/ (float start) hz)))
                               (now (float-time)))
                          (push (cons 'start (time-convert (- now elapsed) 'list))
                                attrs)
                          (push (cons 'etime (time-convert elapsed 'list)) attrs)
                          (push (cons 'pcpu (if (> elapsed 0)
                                                (/ (* 100.0 (+ utime stime))
                                                   (* hz elapsed))
                                              0.0))
                                attrs))))
                    (push (cons 'pri (funcall field 15)) attrs)
                    (push (cons 'nice (funcall field 16)) attrs)
                    (push (cons 'thcount (funcall field 17)) attrs)
                    (push (cons 'vsize (/ (funcall field 20) 1024)) attrs)
                    (push (cons 'rss rss) attrs)
                    (push (cons 'pmem
                                (min 100.0
                                     (/ (* 100.0 rss)
                                        (emacs-cc-census-process-w301--number
                                         "/proc/meminfo"
                                         "MemTotal:[ \t]*\\([0-9]+\\)"
                                         (* 2 1024 1024)))))
                          attrs)))))))
        (let ((command (emacs-cc-census-process-w301--read-file
                        (concat directory "/cmdline"))))
          (when command
            (push (cons 'args
                        (decode-coding-string
                         (emacs-cc-census-process-w301--command-line command comm)
                         'utf-8))
                  attrs)))))
    attrs))

(unless (fboundp 'process-attributes)
  (defun process-attributes (pid)
    "Return a platform-dependent alist of operating system attributes of PID."
    (let ((handler (find-file-name-handler default-directory 'process-attributes)))
      (if handler
          (funcall handler 'process-attributes pid)
        (unless (numberp pid)
          (signal 'wrong-type-argument (list 'numberp pid)))
        (unless (and (>= pid -2147483648) (<= pid 2147483647)
                     (or (integerp pid) (= pid (truncate pid))))
          (signal 'error
                  (list "Not an in-range integer, integral float, or cons of integers")))
        (emacs-cc-census-process-w301--linux-attributes (truncate pid))))))

(provide 'emacs-cc-census-process-w301)
;;; emacs-cc-census-process-w301.el ends here
