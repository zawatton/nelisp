;;; emacs-process-posix-spawn.el --- Linux PTY spawn reference -*- lexical-binding: t; -*-

(require 'emacs-process-posix-signals)

(defvar emacs-process-posix--spawn-memory nil
  "External memory owners for the current spawn operation.")

(defvar emacs-process-posix--spawn-arena nil
  "Current external scratch mapping: address, capacity and used bytes.")
(defvar emacs-process-posix--pending-memory-releases nil
  "Owners whose release failed; retry them at the next spawn.")

(defvar emacs-process-posix--environment-cache nil
  "Small LRU of Lisp-owned encoded child environments.
Each entry is a content snapshot and byte string, never a foreign pointer;
the pointer vector is rebuilt in the per-spawn arena.")
(defconst emacs-process-posix--nul-string (string 0)
  "One-character NUL string used to identify C string boundaries.")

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
  (let* ((bytes
          ;; `utf-8-unix' leaves unibyte strings and ASCII alone: a multibyte
          ;; string with as many bytes as characters is ASCII.
          (cond (coding (encode-coding-string text coding t))
                ((not (multibyte-string-p text)) text)
                ((= (string-bytes text) (length text)) (string-as-unibyte text))
                (t (encode-coding-string text 'utf-8-unix t))))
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

(defvar emacs-process-posix-blocked-signals nil
  "(SIGPROCMASK-SYSCALL . SIGSET) the parent blocks, or nil.")

(defun emacs-process-posix--child-chdir (directory)
  ;; GNU callproc.c's child_setup exits with EXIT_CANCELED if chdir fails
  ;; after the directory has been checked in the parent.
  ;; The terminal session blocks SIGHUP to read it from a descriptor;
  ;; children must receive it (rt_sigprocmask SIG_UNBLOCK).
  (when (bound-and-true-p emacs-process-posix-blocked-signals)
    (syscall-direct (car emacs-process-posix-blocked-signals)
                    1 (cdr emacs-process-posix-blocked-signals) 0 8 0 0))
  (when (and directory (< (syscall-direct 80 directory 0 0 0 0 0) 0))
    (syscall-direct 60 125 0 0 0 0 0)))

(defun emacs-process-posix--environment (directory)
  "Build the fork-path environment, correcting an existing PWD."
  (if (not directory)
      process-environment
    (let* ((entries process-environment)
           (effective (if (fboundp 'nelisp--env-effective)
                          (nelisp--env-effective entries)
                        (emacs-process-posix--environment-alist entries)))
           (pwd-cell (assoc "PWD" effective))
           environment)
      (while (and (consp entries) (stringp (car entries)))
        (let ((entry (pop entries)))
          (unless (or (equal entry "PWD") (string-prefix-p "PWD=" entry))
            (push entry environment))))
      (when (and pwd-cell (cdr pwd-cell))
        (push (concat "PWD=" (directory-file-name directory)) environment))
      (nreverse environment))))

(defun emacs-process-posix--resolved-environment (entries directory)
  "Build ENTRIES for libc spawn with GNU ordering and tombstone rules.
The scan stops at the first non-string entry, as GNU Emacs does when
building an environment block.  DISPLAY may fall back to the selected
frame and then `initial-environment'."
  (let* ((display-present (emacs-process-posix--environment-has-variable-p
                           entries "DISPLAY" t))
         (pwd-value (emacs-process-posix--environment-first-value
                     entries "PWD" nil))
         (display (and (not display-present)
                       (emacs-process-posix--environment-display-fallback)))
         (seen (make-hash-table :test 'equal))
         (result nil))
    (when (and directory pwd-value)
      (let ((encoded-directory
             (encode-coding-string
              (directory-file-name directory)
              (or file-name-coding-system default-file-name-coding-system)
              t)))
        (puthash "PWD" t seen)
        (push (concat "PWD=" encoded-directory) result)))
    (when (and display (not display-present))
      (puthash "DISPLAY" t seen)
      (push (concat "DISPLAY=" display) result))
    (let ((cur entries))
      (while (and (consp cur) (stringp (car cur)))
        (let* ((entry (car cur))
               (parts (emacs-process-posix--environment-c-name-parts entry))
               (separator (cdr parts))
               (name (car parts)))
          (let ((byte-name (emacs-process-posix--environment-raw-bytes name)))
            (unless (gethash byte-name seen)
              (puthash byte-name t seen)
            ;; A bare name is a first-wins tombstone.  It suppresses any
            ;; later assignment but is omitted from the child's envp.
              (when separator (push entry result)))))
        (setq cur (cdr cur))))
    (nreverse result)))

(defun emacs-process-posix--environment-separator (entry)
  "Return the first equals position before a NUL in ENTRY, if present."
  (cdr (emacs-process-posix--environment-c-name-parts entry)))

(defun emacs-process-posix--environment-c-name-parts (entry)
  "Return ENTRY's C-visible name and equals position as a cons."
  (let* ((nul (string-search emacs-process-posix--nul-string entry))
         (equals (string-search "=" entry))
         (separator (and equals (or (not nul) (< equals nul)) equals))
         (name-end (or separator nul (length entry))))
    (cons (substring entry 0 name-end) separator)))

(defun emacs-process-posix--environment-has-variable-p
    (entries name stop-at-nonstring)
  "Whether ENTRIES specifies NAME, optionally stopping at non-strings."
  (let ((cur entries) (found nil))
    (while (and (consp cur) (not found)
                (or (not stop-at-nonstring) (stringp (car cur))))
      (let ((entry (car cur)))
        ;; Only an entry starting with NAME can set it; most do not.
        (when (and (stringp entry) (string-prefix-p name entry))
          (let* ((parts (emacs-process-posix--environment-c-name-parts entry))
                 (entry-name (car parts)))
            (setq found
                  (equal entry-name name))))
        )
      (setq cur (cdr cur)))
    found))

(defun emacs-process-posix--environment-first-value
    (entries name stop-at-nonstring)
  "Return the first assigned NAME value in ENTRIES, or nil if unset.
When STOP-AT-NONSTRING is nil, inspect every cons cell, matching GNU's
`getenv_internal_1' use for the special PWD lookup."
  (let ((cur entries) (done nil) (value nil))
    (while (and (consp cur) (not done)
                (or (not stop-at-nonstring) (stringp (car cur))))
      (let ((entry (car cur)))
        (when (and (stringp entry) (string-prefix-p name entry))
          (let ((separator
                 (emacs-process-posix--environment-separator entry)))
            (when (or (and separator
                           (= separator (length name))
                           (equal (substring entry 0 separator) name))
                      (and (not separator) (equal entry name)))
              (setq done t)
              (when separator
                (setq value (substring entry (1+ separator)))))))
        )
      (setq cur (cdr cur)))
    value))

(defun emacs-process-posix--environment-raw-bytes (string)
  "Return STRING's SSDATA bytes, preserving byte-8 multibyte storage."
  (let* ((bytes (string-as-unibyte string))
         (byte-count (string-bytes string)))
    (if (or (= (length bytes) byte-count)
            (not (fboundp 'string-byte)))
        bytes
      (let ((raw (string-as-unibyte (make-string byte-count 0)))
            (index 0))
        (while (< index byte-count)
          (aset raw index (string-byte string index))
          (setq index (1+ index)))
        raw))))

(defvar emacs-process-posix--initial-display nil
  "(ENTRIES . VALUE): a copy of `initial-environment' and its DISPLAY.")

(defun emacs-process-posix--initial-display (entries)
  "Return the DISPLAY of ENTRIES, looked up once while they stay the same.
The comparison with the copy costs far less than the search."
  (if (and emacs-process-posix--initial-display
           (equal entries (car emacs-process-posix--initial-display)))
      (cdr emacs-process-posix--initial-display)
    (let ((value (emacs-process-posix--environment-first-value
                  entries "DISPLAY" nil))
          (cur entries)
          (copy nil))
      (while (consp cur)
        (push (if (stringp (car cur)) (copy-sequence (car cur)) (car cur)) copy)
        (setq cur (cdr cur)))
      (unless cur
        (setq emacs-process-posix--initial-display
              (cons (nreverse copy) value)))
      value)))

(defun emacs-process-posix--environment-display-fallback ()
  "Return frame DISPLAY, then `initial-environment' DISPLAY, if present."
  (let ((frame-display
         (and (fboundp 'frame-parameter)
              (condition-case nil (frame-parameter nil 'display)
                (error nil)))))
    (if (stringp frame-display)
        frame-display
      (and (boundp 'initial-environment)
           (emacs-process-posix--initial-display initial-environment)))))

(defun emacs-process-posix--environment-snapshot (entries)
  "Copy string contents and stop state from ENTRIES."
  (let ((cur entries) (copy nil))
    (while (and (consp cur) (stringp (car cur)))
      (push (copy-sequence (car cur)) copy)
      (setq cur (cdr cur)))
    (vector (nreverse copy) (and (consp cur) t))))

(defun emacs-process-posix--environment-snapshot-matches-p
    (entries snapshot)
  "Whether ENTRIES has the prefix and stop state SNAPSHOT.
`equal' is enough to compare the strings: a unibyte and a multibyte one are
equal only when their bytes are."
  (let ((cur entries) (old (aref snapshot 0)))
    (if (not (aref snapshot 1))
        (equal entries old)
      (while (and old (consp cur) (stringp (car cur)) (equal (car cur) (car old)))
        (setq cur (cdr cur) old (cdr old)))
      (and (not old)
           (consp cur)
           (not (stringp (car cur)))))))

(defun emacs-process-posix--environment-tail-pwd (entries snapshot directory)
  "Return PWD's full-list value only for a malformed environment tail."
  (and directory (aref snapshot 1)
       (emacs-process-posix--environment-first-value entries "PWD" nil)))

(defun emacs-process-posix--same-cached-string-p (string snapshot)
  (or (and (null string) (null snapshot))
      (and (stringp string) (vectorp snapshot)
           (eq (multibyte-string-p string) (aref snapshot 0))
           (equal string (aref snapshot 1)))))

(defun emacs-process-posix--environment-cache-entry
    (entries directory)
  "Find a matching encoded environment cache entry, or build one."
  (let* ((coding (or file-name-coding-system
                     default-file-name-coding-system))
         (locale locale-coding-system)
         (cache emacs-process-posix--environment-cache)
         (hit nil)
         (display-known nil)
         (display nil)
         (tail-pwd-known nil)
         (tail-pwd nil))
    (while (and cache (not hit))
      (let ((candidate (car cache)))
        (when (and (equal coding (aref candidate 2))
                   (equal locale (aref candidate 3))
                   (emacs-process-posix--same-cached-string-p
                    directory (aref candidate 1))
                   (emacs-process-posix--environment-snapshot-matches-p
                    entries (aref candidate 0))
                   (progn
                     (unless tail-pwd-known
                       (setq tail-pwd
                             (emacs-process-posix--environment-tail-pwd
                              entries (aref candidate 0) directory)
                             tail-pwd-known t))
                     (equal tail-pwd (aref candidate 8))))
          (if (aref candidate 4)
              (setq hit candidate)
            (unless display-known
              (setq display (emacs-process-posix--environment-display-fallback)
                    display-known t))
            (when (emacs-process-posix--same-cached-string-p
                   display (aref candidate 5))
              (setq hit candidate))))
      (setq cache (cdr cache))))
    (if hit
        (progn
          (setq emacs-process-posix--environment-cache
                (cons hit (delq hit emacs-process-posix--environment-cache)))
          hit)
      (let* ((display-present
              (emacs-process-posix--environment-has-variable-p
               entries "DISPLAY" t))
             (resolved (emacs-process-posix--resolved-environment
                        entries directory))
             (snapshot (emacs-process-posix--environment-snapshot entries))
             (tail-pwd (emacs-process-posix--environment-tail-pwd
                        entries snapshot directory))
             (display-key (and (not display-present)
                               (or (and display-known display)
                                   (and (not display-known)
                                        (emacs-process-posix--environment-display-fallback)))))
             (byte-info (emacs-process-posix--serialize-environment resolved))
             ;; Slots: source snapshot, directory snapshot, filename coding,
             ;; locale coding, explicit DISPLAY, fallback DISPLAY snapshot,
             ;; contiguous bytes, pointer offsets, malformed-tail PWD value.
             (entry (vector snapshot
                            (and directory
                                 (vector (multibyte-string-p directory)
                                         (copy-sequence directory)))
                            coding locale (if display-present t nil)
                            (and display-key
                                 (vector (multibyte-string-p display-key)
                                         (copy-sequence display-key)))
                            (car byte-info) (cdr byte-info) tail-pwd)))
        (setq emacs-process-posix--environment-cache
              (cons entry (if (> (length emacs-process-posix--environment-cache) 3)
                              (butlast emacs-process-posix--environment-cache)
                            emacs-process-posix--environment-cache)))
        entry))))

(defun emacs-process-posix--serialize-environment (entries)
  "Return (BYTES . OFFSETS) for GNU-compatible ENTRIES.
Environment strings are copied as their existing internal bytes: GNU's
`make_environment_block' uses SSDATA directly, while `setenv' has already
encoded values according to `locale-coding-system'."
  (let ((cur entries) (chunks nil) (offsets nil) (offset 0)
        (nul (string-as-unibyte emacs-process-posix--nul-string)))
    (while cur
      (let* ((entry (car cur))
             (raw (emacs-process-posix--environment-raw-bytes entry)))
        (push offset offsets)
        (push raw chunks)
        (push nul chunks)
        (setq offset (+ offset (length raw) 1)
              cur (cdr cur))))
    (cons (apply #'concat (nreverse chunks))
          (vconcat (nreverse offsets)))))

(defun emacs-process-posix--cached-environment-vector (entries directory)
  "Materialize cached ENTRIES in this spawn's arena and return envp."
  (let* ((cache (emacs-process-posix--environment-cache-entry
                 entries directory))
         (bytes (aref cache 6))
         (offsets (aref cache 7))
         (base (emacs-process-posix--allocate (max 1 (length bytes))))
         (vector (emacs-process-posix--allocate (* 8 (1+ (length offsets))))))
    (when (> (length bytes) 0)
      (if (fboundp 'ptr-write-bytes)
          (ptr-write-bytes base bytes)
        (dotimes (i (length bytes))
          (ptr-write-u8 base i (aref bytes i)))))
    (dotimes (i (length offsets))
      (ptr-write-u64 vector (* 8 i) (+ base (aref offsets i))))
    (ptr-write-u64 vector (* 8 (length offsets)) 0)
    vector))

(defun emacs-process-posix--exec-gate ()
  "Return (READ . WRITE), a close-on-exec pipe to make before forking.
GNU spawns with `vfork', whose parent resumes only once the child has executed
its program or exited.  After `fork' the parent must wait for that itself:
until then the child has no session of its own, and a signal to its process
group, as `interrupt-process' sends, would find none."
  (let ((word (emacs-process-posix--allocate 8)))
    ;; pipe2 with O_CLOEXEC.
    (unless (= (syscall-direct 293 word #x80000 0 0 0 0) 0)
      (error "Cannot create spawn pipe"))
    (let ((pair (ptr-read-u64 word 0)))
      (cons (logand pair #xffffffff) (ash pair -32)))))

(defun emacs-process-posix--await-exec (gate)
  "In the parent, wait until the child holds no end of GATE, then close it."
  (syscall-direct 3 (cdr gate) 0 0 0 0 0)
  (setcdr gate -1)
  ;; Nothing is written: the read ends at end of file.  -4 is EINTR.
  (let ((byte (emacs-process-posix--allocate 8)))
    (while (= (syscall-direct 0 (car gate) byte 1 0 0 0) -4)))
  (syscall-direct 3 (car gate) 0 0 0 0 0)
  (setcar gate -1))

(defun emacs-process-posix--close-gate (gate)
  "Close whatever ends of GATE are still open."
  (when gate
    (when (>= (car gate) 0) (syscall-direct 3 (car gate) 0 0 0 0 0))
    (when (>= (cdr gate) 0) (syscall-direct 3 (cdr gate) 0 0 0 0 0))))

(defun emacs-process-posix-spawn-pty (command &optional separate-stderr directory pipe-side)
  "Create a controlling PTY using the existing raw OS primitives.
PIPE-SIDE `input' or `output' gives that side of the child a pipe instead,
for a `:connection-type' cons such as (pipe . pty)."
  (unless (memq system-type '(gnu/linux darwin))
    (error "PTY spawn is qualified only on Linux and macOS"))
  (emacs-process-posix--retry-memory-releases)
  (let ((emacs-process-posix--spawn-memory nil)
        (emacs-process-posix--spawn-arena nil)
        (master -1) (input -1) (handed-off nil) (gate nil)
        (error-read -1) (error-write -1)
        ;; The pipe of PIPE-SIDE: the child's end and ours.
        (child-end -1) (parent-end -1))
    (unwind-protect
      (progn
        (when separate-stderr
          (let ((word (emacs-process-posix--allocate 8)))
            (unless (= (syscall-direct 22 word 0 0 0 0 0) 0)
              (error "Cannot create stderr pipe"))
            (let ((pair (ptr-read-u64 word 0)))
              (setq error-read (logand pair #xffffffff) error-write (ash pair -32)))))
        (when pipe-side
          (let ((word (emacs-process-posix--allocate 8)))
            (unless (= (syscall-direct 22 word 0 0 0 0 0) 0)
              (error "Cannot create pipe"))
            (let* ((pair (ptr-read-u64 word 0))
                   (readfd (logand pair #xffffffff)) (writefd (ash pair -32)))
              (if (eq pipe-side 'input)
                  (setq child-end readfd parent-end writefd)
                (setq child-end writefd parent-end readfd)))))
      (let* ((_master (setq master (syscall-direct 257 -100 (emacs-process-posix--cstring "/dev/ptmx") 258 0 0 0)))
             (word (emacs-process-posix--allocate 64)) (pid -1)
             (path (emacs-process-posix--cstring (car command)))
             (argv (emacs-process-posix--string-vector command))
             (cwd (emacs-process-posix--cwd-pointer directory))
             (envp (emacs-process-posix--cached-environment-vector
                    process-environment directory)))
        (when (< master 0) (error "Cannot open PTY master"))
        (ptr-write-u64 word 0 0)
        (unless (= (syscall-direct 16 master #x40045431 word 0 0 0) 0)
          (error "Cannot unlock PTY"))
        (unless (= (syscall-direct 16 master #x80045430 word 0 0 0) 0)
          (error "Cannot query PTY slave"))
        (let* ((slave-name (format "/dev/pts/%d" (ptr-read-u64 word 0)))
               (slave-path (emacs-process-posix--cstring slave-name)))
          (setq input (if (eq pipe-side 'input)
                          parent-end
                        (syscall-direct 32 master 0 0 0 0 0)))
          (when (< input 0)
            (error "Cannot duplicate PTY master"))
          ;; Set the terminal up here; the child only has to open it.
          ;; O_RDWR | O_NOCTTY | O_CLOEXEC.
          (let ((slave (syscall-direct 257 -100 slave-path #x80102 0 0 0)))
            (when (< slave 0) (error "Cannot open PTY slave"))
            (unwind-protect
                (progn
                  (unless (= (syscall-direct 16 slave #x5401 word 0 0 0) 0)
                    (error "Cannot read the PTY settings"))
                  (ptr-write-u64 word 0
                                 (logand (ptr-read-u64 word 0)
                                         (lognot #x400000000)))
                  ;; GNU's child_setup_tty also clears ECHO (lflag, bit 3 of
                  ;; the word at byte 12): the child must not see its input
                  ;; echoed.
                  (ptr-write-u64 word 8
                                 (logand (ptr-read-u64 word 8)
                                         (lognot #x800000000)))
                  (unless (= (syscall-direct 16 slave #x5402 word 0 0 0) 0)
                    (error "Cannot set the PTY up"))
                  ;; A pipe on one side is set up by the forked child.
                  (setq pid (and (not pipe-side)
                                 (emacs-process-posix--spawn-pty-child
                                  path argv envp cwd slave-path
                                  (list master input error-read error-write)
                                  (if separate-stderr error-write -1)))))
              (syscall-direct 3 slave 0 0 0 0 0)))
          (unless pid
            (setq gate (emacs-process-posix--exec-gate))
            (setq pid (syscall-direct 57 0 0 0 0 0 0)))
          (cond
           ((< pid 0)
            (error "Cannot fork PTY child"))
           ((= pid 0)
            (syscall-direct 3 master 0 0 0 0 0)
            (syscall-direct 3 input 0 0 0 0 0)
            (when (eq pipe-side 'output)
              (syscall-direct 3 parent-end 0 0 0 0 0))
            (when (>= error-read 0) (syscall-direct 3 error-read 0 0 0 0 0))
            (if (< (syscall-direct 112 0 0 0 0 0 0) 0)
                (syscall-direct 60 127 0 0 0 0 0))
            (let ((slave (syscall-direct 257 -100 slave-path 2 0 0 0)))
              (when (< slave 0) (syscall-direct 60 127 0 0 0 0 0))
              (syscall-direct 16 slave #x540e 0 0 0 0)
              (syscall-direct 33 (if (eq pipe-side 'input) child-end slave)
                              0 0 0 0 0)
              (syscall-direct 33 (if (eq pipe-side 'output) child-end slave)
                              1 0 0 0 0)
              (syscall-direct 33 (cond (separate-stderr error-write)
                                       ((eq pipe-side 'output) child-end)
                                       (t slave))
                              2 0 0 0 0)
              (when (> child-end 2) (syscall-direct 3 child-end 0 0 0 0 0))
              (when (> error-write 2) (syscall-direct 3 error-write 0 0 0 0 0))
              (when (> slave 2) (syscall-direct 3 slave 0 0 0 0 0))
              (emacs-process-posix--child-chdir cwd)
              (syscall-direct 59 path argv envp 0 0 0)
              (syscall-direct 60 127 0 0 0 0 0)))
           (t
            (when pipe-side
              (syscall-direct 3 child-end 0 0 0 0 0)
              (setq child-end -1))
            (syscall-direct 72 master 4 2048 0 0 0)
            (when (eq pipe-side 'output)
              (syscall-direct 72 parent-end 4 2048 0 0 0))
            (let ((process (vector 1886547811 pid
                                   (if (eq pipe-side 'output) parent-end master)
                                   0 0 input)))
              (when (eq pipe-side 'input)
                (emacs-process--native-set-metadata process :stdin-pipe t))
              (when (eq pipe-side 'output)
                (emacs-process--native-set-metadata process :stdout-pipe t))
              (emacs-process--native-set-metadata process :pty-master master)
              (emacs-process--native-set-metadata process :tty-name slave-name)
              (when separate-stderr
                (syscall-direct 3 error-write 0 0 0 0 0)
                (setq error-write -1)
                (syscall-direct 72 error-read 4 2048 0 0 0)
                (emacs-process--native-set-metadata process :stderr-fd error-read))
              (when gate (emacs-process-posix--await-exec gate))
              (setq handed-off t)
              process))))))
      (when (>= child-end 0) (syscall-direct 3 child-end 0 0 0 0 0))
      (emacs-process-posix--close-gate gate)
      (unless handed-off
        (when (and (eq pipe-side 'output) (>= parent-end 0))
          (syscall-direct 3 parent-end 0 0 0 0 0))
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
  (or (and (not separate-stderr)
           (emacs-process-posix-spawn-capture
            (car command) (cdr command) directory nil directory t))
      (emacs-process-posix--fork-pipe command separate-stderr directory)))

(defun emacs-process-posix--fork-pipe (command separate-stderr directory)
  "Spawn a pipe child when the libc file actions cannot represent it."
  (emacs-process-posix--retry-memory-releases)
  (let ((emacs-process-posix--spawn-memory nil)
        (emacs-process-posix--spawn-arena nil)
        (error-read -1) (error-write -1) (handed-off nil) (gate nil))
    (unwind-protect
      (progn
        (when separate-stderr
          (let ((word (emacs-process-posix--allocate 8)))
            (unless (= (syscall-direct 22 word 0 0 0 0 0) 0)
              (error "Cannot create stderr pipe"))
            (let ((pair (ptr-read-u64 word 0)))
              (setq error-read (logand pair #xffffffff) error-write (ash pair -32)))))
      (let* ((out (emacs-process-posix--allocate 8)) (in (emacs-process-posix--allocate 8))
             (path (emacs-process-posix--cstring (car command)))
             (argv (emacs-process-posix--string-vector command))
             (cwd (emacs-process-posix--cwd-pointer directory))
             (envp (emacs-process-posix--string-vector
                    (emacs-process-posix--environment directory))))
        (unless (= (syscall-direct 22 out 0 0 0 0 0) 0) (error "Cannot create output pipe"))
        (let* ((pair (ptr-read-u64 out 0))
               (readfd (logand pair #xffffffff)) (writefd (ash pair -32)))
          (unless (= (syscall-direct 22 in 0 0 0 0 0) 0)
            (syscall-direct 3 readfd 0 0 0 0 0)
            (syscall-direct 3 writefd 0 0 0 0 0)
            (error "Cannot create input pipe"))
          (let* ((pair (ptr-read-u64 in 0))
                 (child-input (logand pair #xffffffff)) (parent-input (ash pair -32))
                 (pid (progn (setq gate (emacs-process-posix--exec-gate))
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
              (let* ((errno (- (syscall-direct 59 path argv envp 0 0 0)))
                     (reason (pcase errno
                               (2 "No such file or directory")
                               (7 "Argument list too long")
                               (8 "Exec format error")
                               (13 "Permission denied")
                               (_ (format "errno %d" errno))))
                     (line (format "Error: execve: %s\n" reason))
                     (message (emacs-process-posix--cstring line)))
                (syscall-direct 1 2 message (length line) 0 0 0))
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
                (emacs-process-posix--await-exec gate)
                (setq handed-off t)
                process)))))))
      (emacs-process-posix--close-gate gate)
      (when (>= error-write 0) (syscall-direct 3 error-write 0 0 0 0 0))
      (when (and (not handed-off) (>= error-read 0))
        (syscall-direct 3 error-read 0 0 0 0 0))
      ;; MAP_PRIVATE mappings remain valid in the child until exec/exit.
      ;; The parent releases every scratch/string owner, including errors.
      (emacs-process-posix--release-memory emacs-process-posix--spawn-memory))))

(defvar emacs-process-posix--discard-symbols nil
  "Resolved glibc spawn symbols, keyed by the current runtime environment.")

(defun emacs-process-posix--resolve-capture-symbols ()
  "Return the cached glibc symbols needed by the synchronous capture path."
  (when (and (eq system-type 'gnu/linux)
             (string-prefix-p "x86_64" system-configuration)
             (fboundp 'ptr-call) (boundp 'nelisp--initial-environment))
    (unless (and (eq (car emacs-process-posix--discard-symbols)
                     nelisp--initial-environment)
                 (vectorp (cdr emacs-process-posix--discard-symbols))
                 (>= (length (cdr emacs-process-posix--discard-symbols)) 12))
      ;; Cold boot replaces this list. Never keep addresses from the
      ;; process that produced a dump.
      (setq emacs-process-posix--discard-symbols
            (cons nelisp--initial-environment
                  (ignore-errors
                    (require 'nl-ffi)
                    (let* ((lib (nl-ffi--dlopen "libc.so.6"))
                           (addresses
                            (mapcar (lambda (name) (nl-ffi--dlsym lib name))
                                    '("posix_spawn"
                                      "posix_spawn_file_actions_init"
                                      "posix_spawn_file_actions_addopen"
                                      "posix_spawn_file_actions_adddup2"
                                      "posix_spawn_file_actions_destroy"
                                      "environ"
                                      "posix_spawn_file_actions_addclose"
                                      "posix_spawnattr_init"
                                      "posix_spawnattr_setflags"
                                      "posix_spawnattr_destroy"))))
                      (unless (memq 0 addresses)
                        (vconcat
                         addresses
                         (vector
                          (or (ignore-errors
                                (nl-ffi--dlsym
                                 lib "posix_spawn_file_actions_addchdir_np"))
                              0)
                          (nl-ffi--dlsym
                           lib "posix_spawnattr_setsigdefault")))))))))
    (cdr emacs-process-posix--discard-symbols)))

(defun emacs-process-posix--spawn-attributes (symbols attributes flags)
  "Initialize ATTRIBUTES, 336 bytes, with posix_spawn FLAGS; non-nil on success.
The child also gets the default action for SIGPIPE, which the runtime ignores."
  (and (= (ptr-call (aref symbols 7) attributes 0 0 0 0 0) 0)
       (let ((set (emacs-process-posix--allocate 128)))
         (dotimes (index 16) (ptr-write-u64 set (* 8 index) 0))
         (ptr-write-u64 set 0 (ash 1 12))
         (= (ptr-call (aref symbols 11) attributes set 0 0 0 0) 0))
       ;; POSIX_SPAWN_SETSIGDEF is 4.
       (= (ptr-call (aref symbols 8) attributes (logior 4 flags) 0 0 0 0) 0)))

(defun emacs-process-posix--spawn-pty-child
    (path argv envp directory slave-path close-fds stderr-fd)
  "Start the program PATH on the terminal SLAVE-PATH with posix_spawn.
The child leads a new session, whose controlling terminal the one it opens
becomes.  CLOSE-FDS are the parent's descriptors it must not keep; STDERR-FD,
when non-negative, is its standard error.  PATH, ARGV, ENVP, DIRECTORY and
SLAVE-PATH are C pointers.  Return the process id, or nil to have the caller
fork instead, which also reports what cannot be executed."
  (when-let* ((symbols (emacs-process-posix--resolve-capture-symbols))
              (_ (or (not directory) (/= (aref symbols 10) 0))))
    (let ((pid (emacs-process-posix--allocate 8))
          (actions (emacs-process-posix--allocate 80))
          (attributes (emacs-process-posix--allocate 336)))
      (when (= (ptr-call (aref symbols 1) actions 0 0 0 0 0) 0)
        (unwind-protect
            (when (and (= (ptr-call (aref symbols 2) actions 0 slave-path 2 0 0) 0)
                       (= (ptr-call (aref symbols 3) actions 0 1 0 0 0) 0)
                       (= (ptr-call (aref symbols 3) actions
                                    (if (>= stderr-fd 0) stderr-fd 0) 2 0 0 0) 0)
                       (let ((ok t))
                         (dolist (fd close-fds ok)
                           (when (and (> fd 2)
                                      (/= (ptr-call (aref symbols 6) actions fd 0 0 0 0) 0))
                             (setq ok nil))))
                       (or (not directory)
                           (= (ptr-call (aref symbols 10) actions directory 0 0 0 0) 0))
                       ;; POSIX_SPAWN_SETSID is #x80.
                       (emacs-process-posix--spawn-attributes symbols attributes #x80)
                       (= (ptr-call (aref symbols 0) pid path actions attributes argv envp) 0))
              (ptr-read-u32 pid 0))
          (ptr-call (aref symbols 4) actions 0 0 0 0 0))))))

(defun emacs-process-posix--environment-alist (entries)
  "Return first-wins (NAME . VALUE) cells for environment ENTRIES."
  (let ((result nil))
    (dolist (entry entries)
      (when (stringp entry)
        (let* ((separator (string-match "=" entry))
               (name (if separator (substring entry 0 separator) entry)))
          (unless (assoc name result)
            (push (cons name (and separator
                                  (substring entry (1+ separator))))
                  result)))))
    (nreverse result)))

(defun emacs-process-posix-spawn-capture
    (program args &optional directory discard-stderr change-directory async)
  "Spawn PROGRAM with ARGS and return its native process vector.
Return nil when libc spawn is unavailable. The vector uses the same layout
as `nelisp-process-start' so the caller retains its existing read/wait path.
ASYNC connects a parent-writable stdin pipe and makes stdout nonblocking.
Otherwise stdin is /dev/null. DIRECTORY, when non-nil, changes the
child's PWD environment entry. When CHANGE-DIRECTORY is non-nil, change the
child's directory with glibc's optional addchdir_np action. When
DISCARD-STDERR is non-nil, route fd 2 to /dev/null instead of the output
pipe."
  (when-let* ((symbols (emacs-process-posix--resolve-capture-symbols))
              (_ (and (>= (length symbols) 12)
                      (or (not change-directory)
                          (/= (aref symbols 10) 0)))))
    (emacs-process-posix--retry-memory-releases)
    (let ((emacs-process-posix--spawn-memory nil)
          (emacs-process-posix--spawn-arena nil)
          (readfd -1) (writefd -1) (child -1) (status-ptr nil)
          (child-input -1) (parent-input -1)
          (handed-off nil)
          (actions-ready nil) (actions-ptr nil) (actions nil) (proc nil)
          (attrs-ready nil) (attrs-valid nil) (attrs-ptr nil))
      (unwind-protect
          (let* ((pair-ptr (emacs-process-posix--allocate 8))
                 (pid-ptr (emacs-process-posix--allocate 8))
                 (_status-ptr (setq status-ptr (emacs-process-posix--allocate 8)))
                 (_actions (setq actions-ptr (emacs-process-posix--allocate 80)
                                 actions actions-ptr))
                 (_attrs (setq attrs-ptr (emacs-process-posix--allocate 336)))
                 (_proc (setq proc (vector 1886547811 0 -1 0 -1 -1)))
                 (argv (emacs-process-posix--string-vector (cons program args)))
                 (null-file (emacs-process-posix--cstring "/dev/null"))
                 (envp (emacs-process-posix--cached-environment-vector
                        process-environment directory))
                 (spawn-error nil))
            (unless (= (syscall-direct 293 pair-ptr 524288 0 0 0 0) 0)
              (error "Cannot create process output pipe"))
            (let ((pair (ptr-read-u64 pair-ptr 0)))
              (setq readfd (logand pair #xffffffff)
                    writefd (ash pair -32)))
            (when async
              (unless (= (syscall-direct 293 pair-ptr 524288 0 0 0 0) 0)
                (error "Cannot create process input pipe"))
              (let ((pair (ptr-read-u64 pair-ptr 0)))
                (setq child-input (logand pair #xffffffff)
                      parent-input (ash pair -32))))
            ;; The file actions below assume pipe fds are above stdio.
            ;; If the parent had a closed standard fd, restore it by closing
            ;; the pipe ends and let the established backend handle the call.
            (when (or (<= readfd 2) (<= writefd 2))
              (syscall-direct 3 readfd 0 0 0 0 0)
              (syscall-direct 3 writefd 0 0 0 0 0)
              (setq readfd -1 writefd -1))
            (when (and (>= readfd 3)
                       (or (not async)
                           (and (> child-input 2) (> parent-input 2)
                                (= (syscall-direct 72 readfd 4 2048 0 0 0) 0)))
                       (= (ptr-call (aref symbols 1) actions 0 0 0 0 0) 0))
              (setq actions-ready t)
              (unless (and (if async
                               (= (ptr-call (aref symbols 3) actions child-input 0 0 0 0) 0)
                             (= (ptr-call (aref symbols 2) actions 0 null-file 0 0 0) 0))
                           (= (ptr-call (aref symbols 3) actions writefd 1 0 0 0) 0)
                           (if discard-stderr
                               (= (ptr-call (aref symbols 2) actions 2 null-file 1 0 0) 0)
                             (= (ptr-call (aref symbols 3) actions writefd 2 0 0 0) 0))
                           (or (not change-directory)
                               (= (ptr-call (aref symbols 10) actions
                                            (emacs-process-posix--cwd-pointer directory)
                                            0 0 0 0) 0))
                           (= (ptr-call (aref symbols 6) actions readfd 0 0 0 0) 0)
                           (= (ptr-call (aref symbols 6) actions writefd 0 0 0 0) 0))
                (setq actions nil)))
            (when (emacs-process-posix--spawn-attributes symbols attrs-ptr #x80)
              (setq attrs-ready t attrs-valid t))
            (when (and actions-ready actions attrs-valid (> envp 0))
              (let ((inhibit-quit t))
                (setq spawn-error
                      (ptr-call (aref symbols 0) pid-ptr
                                (ptr-read-u64 argv 0) actions attrs-ptr argv envp))
                (when (and (integerp spawn-error) (= spawn-error 0))
                  (setq child (ptr-read-u32 pid-ptr 0))))
              (when actions-ready
                (ptr-call (aref symbols 4) actions 0 0 0 0 0)
                (setq actions-ready nil))
              (when attrs-ready
                (ptr-call (aref symbols 9) attrs-ptr 0 0 0 0 0)
                (setq attrs-ready nil attrs-valid nil)))
              (when (and spawn-error (= spawn-error 0))
                (syscall-direct 3 writefd 0 0 0 0 0)
                (setq writefd -1)
                (aset proc 1 child)
                (aset proc 2 readfd)
                (aset proc 5 parent-input)
                (when async
                  (emacs-process--native-set-metadata proc :nonblocking-output t))
                (setq handed-off t))
            (when (and spawn-error (/= spawn-error 0))
              (pcase spawn-error
                (2 (signal 'file-missing
                           (list "Doing vfork"
                                 "No such file or directory" program)))
                (13 (signal 'permission-denied
                            (list "Doing vfork"
                                  "Permission denied" program)))
                (_ (signal 'file-error
                           (list "Spawning program"
                                 (format "errno %d" spawn-error) program)))))
            (and handed-off proc))
        (when actions-ready
          (ignore-errors (ptr-call (aref symbols 4) actions-ptr 0 0 0 0 0)))
        (when attrs-ready
          (ignore-errors (ptr-call (aref symbols 9) attrs-ptr 0 0 0 0 0)))
        (when (and (> child 0) (not handed-off))
          (syscall-direct 62 child 9 0 0 0 0)
          (let ((waited -4))
            (while (= waited -4)
              (setq waited (syscall-direct 61 child status-ptr 0 0 0 0))))
          (setq child -1))
        (when (and (not handed-off) (>= readfd 0))
          (syscall-direct 3 readfd 0 0 0 0 0))
        (when (and (not handed-off) (>= parent-input 0))
          (syscall-direct 3 parent-input 0 0 0 0 0))
        (when (>= child-input 0) (syscall-direct 3 child-input 0 0 0 0 0))
        (when (>= writefd 0) (syscall-direct 3 writefd 0 0 0 0 0))
        (emacs-process-posix--release-memory emacs-process-posix--spawn-memory)))))

(defun emacs-process-posix-spawn-discard (program args)
  "Run PROGRAM with ARGS and all three standard descriptors on /dev/null.
Return its exit status (minus the signal number for a signalled child), or
nil if the libc spawn path is unavailable."
  (when (and (eq system-type 'gnu/linux)
             (string-prefix-p "x86_64" system-configuration)
             (fboundp 'ptr-call) (boundp 'nelisp--initial-environment))
    (when-let* ((symbols (emacs-process-posix--resolve-capture-symbols)))
      (emacs-process-posix--retry-memory-releases)
      (let ((emacs-process-posix--spawn-memory nil)
            (emacs-process-posix--spawn-arena nil))
        (unwind-protect
            (let* ((pid (emacs-process-posix--allocate 8))
                   ;; glibc x86-64 <spawn.h>: two ints, a pointer and 16 ints.
                   (actions (emacs-process-posix--allocate 80))
                   (attributes (emacs-process-posix--allocate 336))
                   (null-file (emacs-process-posix--cstring "/dev/null"))
                   (command (emacs-process-posix--string-vector (cons program args)))
                   (path (ptr-read-u64 command 0))
                   (environment (ptr-read-u64 (aref symbols 5) 0)))
              (when (and (> environment 0)
                         (= (ptr-call (aref symbols 1) actions 0 0 0 0 0) 0))
                (when (unwind-protect
                          (and (= (ptr-call (aref symbols 2) actions 0 null-file 0 0 0) 0)
                               (= (ptr-call (aref symbols 2) actions 1 null-file 1 0 0) 0)
                               (= (ptr-call (aref symbols 3) actions 1 2 0 0 0) 0)
                               (emacs-process-posix--spawn-attributes symbols attributes 0)
                               (= (ptr-call (aref symbols 0) pid path actions attributes
                                            command environment) 0))
                        (ptr-call (aref symbols 4) actions 0 0 0 0 0))
                  (let ((child (ptr-read-u32 pid 0))
                        (status (emacs-process-posix--allocate 8))
                        (waited -4))
                    (while (= waited -4)
                      (setq waited (syscall-direct 61 child status 0 0 0 0)))
                    (if (< waited 0)
                        1
                      (let* ((word (ptr-read-u32 status 0))
                             (signal (logand word 127)))
                        (if (= signal 0) (logand (ash word -8) 255)
                          (- signal))))))))
          (emacs-process-posix--release-memory emacs-process-posix--spawn-memory))))))

(provide 'emacs-process-posix-spawn)
