;;; emacs-process.el --- Process / subprocess substrate (Track I)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track I (2026-05-03) — Layer 2.
;;
;; γ-stage substrate for the Emacs process API.  Two-mode design:
;;
;; - Under host Emacs the unprefixed names (`call-process',
;;   `start-process', etc.) stay bound to the host C primitives;
;;   our bridge gate skips, and the prefixed substrate functions
;;   are thin pass-throughs to whatever the unprefixed name
;;   currently resolves to (= host's C impl).
;;
;; - Under standalone NeLisp the substrate dispatches to registered
;;   standalone primitives first, then to the loaded `nelisp-process'
;;   facade when available.
;;
;; The two-mode test guards against recursion via
;; `indirect-function' equality: if the unprefixed name's resolved
;; function is the same as the substrate (= we ARE the host's
;; binding), we signal rather than recurse.
;;
;; Bridged API (γ MVP):
;;   - call-process / call-process-region / process-file
;;   - start-process / make-process (= placeholder for async)
;;   - processp / process-list / process-status /
;;     process-exit-status / process-buffer / process-name
;;   - process-send-string / process-send-eof / delete-process
;;   - shell-command / shell-command-to-string
;;
;; Variables: shell-command-switch, shell-file-name.
;;
;; Out of scope:
;;   - filter / sentinel callbacks during async runs (= deferred
;;     until we have an event loop integrated with the command
;;     loop)
;;   - process-coding-system handling
;;   - network processes / make-network-process

;;; Code:

(require 'cl-lib)
(require 'emacs-standalone)

(define-error 'emacs-process-error "Process error")
(define-error 'emacs-process-not-implemented
  "Process operation not implemented in this environment"
  'emacs-process-error)

(declare-function nelisp-call-process "nelisp-process"
                  (program &optional infile destination display &rest args))
(declare-function nelisp-call-process-region "nelisp-process"
                  (start end program &optional delete destination display
                         &rest args))
(declare-function nelisp-process-call-process "nelisp-process"
                  (program &optional infile destination display &rest args))
(declare-function nelisp-process-call-process-region "nelisp-process"
                  (start end program &optional delete destination display
                         &rest args))
(declare-function nelisp-process-start "nelisp-process" (program &rest args))
(declare-function nelisp-process-wait "nelisp-process" (proc))
(declare-function nelisp-process-read-output "nelisp-process" (proc n &optional raw))
(declare-function nelisp-process-write "nelisp-process" (proc string))
(declare-function emacs-process-posix-spawn-discard
                  "emacs-process-posix-spawn" (program args))
(declare-function nelisp--process-redirection nil (stdout stderr cwd))
(declare-function nelisp--syscall-readlink nil (path))
(declare-function nelisp-process-delete "nelisp-process" (proc))
(declare-function nelisp-process-close-stdin "nelisp-process" (proc))
(declare-function nelisp-process-poll "nelisp-process" (proc))
(declare-function find-file-name-handler "files" (filename operation))

;;;; --- delegate plumbing ---------------------------------------------

(defconst emacs-process--nelisp-delegates
  '((call-process
     nelisp-process-call-process
     nelisp-call-process)
    (call-process-region
     nelisp-process-call-process-region
     nelisp-call-process-region))
  "Mapping from Emacs process API names to `nelisp-process' facades.
The `nelisp-process-*' names are the current package-shaped primitive
surface; the legacy `nelisp-*' names remain as compatibility fallbacks.")

;; NeLisp Doc 213: the standalone reader ships its own process layer
;; (packages/nelisp-process-adapter: `make-network-process',
;; `accept-process-output', `process-send-string', ...).  In standalone
;; mode `emacs-process-builtins' installs this file's bridges over those
;; names unconditionally, and the bridges then delegate to "the host
;; primitive", which standalone mode does not have -- so a network
;; process the substrate created could not be waited on, written to or
;; deleted, and `accept-process-output' returned nil at once, spinning any
;; loop around it (measured 2026-10-10 in anvil's shared daemon).  The
;; definition each bridge replaces is remembered here and used as the
;; delegate of last resort.
(defvar emacs-process--substrate-primitives nil
  "Alist (SYMBOL . FUNCTION) of process primitives a bridge replaced.")

(defun emacs-process-remember-substrate-primitive (symbol)
  "Remember SYMBOL's current definition before a bridge replaces it.
Definitions that are already this layer's bridges are not remembered."
  (when (and (fboundp symbol)
             (not (assq symbol emacs-process--substrate-primitives)))
    (let ((def (symbol-function symbol)))
      (unless (and (symbolp def)
                   (string-prefix-p "emacs-process-" (symbol-name def)))
        (push (cons symbol def) emacs-process--substrate-primitives)))))

(defvar emacs-process--native-primitives
  (let (alist)
    (dolist (sym '(call-process call-process-region make-process start-process
                   start-process-shell-command process-file))
      (when (and (fboundp sym)
                 ;; `subrp'/`indirect-function' are host-Emacs builtins absent
                 ;; under standalone NeLisp image replay; this host-only subr
                 ;; capture must degrade to an empty alist rather than abort the
                 ;; bridge-image `progn' load (every form after it -- including
                 ;; the GUI bridge session runtime -- would otherwise be lost).
                 (fboundp 'subrp) (fboundp 'indirect-function)
                 (subrp (indirect-function sym)))
        (push (cons sym (symbol-function sym)) alist)))
    alist)
  "True native (subr) process primitives captured at first load.
Captured before any bridge/preload `fset' can alias the unprefixed name
to a wrapper that routes back into this facade.  `emacs-process--delegate'
prefers these in host mode so a leaked wrapper (e.g. one installed by the
runtime-image process preload, which would re-enter `emacs-process-*' and
recurse) never shadows the real primitive.  `defvar' (not `defconst') so a
re-load after a wrapper leak keeps the original subr capture.")

(defvar process-connection-type t
  "Non-nil means subprocesses should use a pseudo-terminal by default.")

(defvar emacs-process--fallback-processes nil
  "Process objects created by the standalone synchronous fallback.")

(defvar emacs-process--fallback-next-pid 10000
  "Synthetic pid counter for standalone fallback process objects.")

(defconst emacs-process--fallback-tag 'emacs-process-fallback
  "Vector tag used for standalone fallback process objects.")

(defvar emacs-process--native-process-metadata nil
  "Metadata alist for native NeLisp process objects.")

(defvar emacs-process--resolved-shell-file-name nil
  "Cached shell path returned by `emacs-process-resolve-shell-file-name'.")

(defun emacs-process--shell-executable-p (path)
  "Return non-nil when PATH names an executable shell."
  (and (stringp path)
       (> (length path) 0)
       (file-executable-p path)))

(defun emacs-process--compute-shell-file-name ()
  "Resolve the preferred POSIX shell path for this host."
  (or (and (emacs-process--shell-executable-p "/bin/sh")
           "/bin/sh")
      (and (fboundp 'executable-find)
           (let ((found (executable-find "sh")))
             (and (emacs-process--shell-executable-p found)
                  found)))
      (and (boundp 'shell-file-name)
           (emacs-process--shell-executable-p shell-file-name)
           shell-file-name)
      "/bin/sh"))

(defun emacs-process-clear-shell-file-name-cache ()
  "Clear the cached shell path so the next resolve re-probes the host."
  (setq emacs-process--resolved-shell-file-name nil))

(defun emacs-process-resolve-shell-file-name ()
  "Return the cached preferred POSIX shell path for this host."
  (or emacs-process--resolved-shell-file-name
      (setq emacs-process--resolved-shell-file-name
            (emacs-process--compute-shell-file-name))))

(defun emacs-process--fallback-process-p (object)
  "Return non-nil when OBJECT is a fallback process vector."
  (and (vectorp object)
       (<= 10 (length object))
       (eq (aref object 0) emacs-process--fallback-tag)))

(defun emacs-process--native-process-p (object)
  "Return non-nil when OBJECT is a native NeLisp process object."
  (and (fboundp 'nelisp-process-object-p)
       (or (ignore-errors (nelisp-process-object-p object))
           ;; A deleted native process stops satisfying the core predicate
           ;; but is still a process whose status must be readable.
           (and (vectorp object) (= (length object) 6)
                (eq (aref object 0) #x70726f63)))))

(defun emacs-process--native-pid (process)
  "Return native PROCESS's PID without confusing its vector with a wrapper."
  (when (emacs-process--native-process-p process)
    (if (and (vectorp process) (= (length process) 6)
             (integerp (aref process 1)))
        (aref process 1)
      (and (fboundp 'nelisp-process-pid)
           (nelisp-process-pid process)))))

(defconst emacs-process--network-tag 'network-process
  "Head symbol of a `nelisp-process-adapter' network-process vector.")

(defun emacs-process--network-process-p (object)
  "Return non-nil when OBJECT is a network-process vector.
`packages/nelisp-process-adapter' (nelisp Doc 194) represents a network
process as `[network-process NAME STATUS FD PROPS]', a third shape
beside the fallback and native ones.  In Emacs a network process IS a
process, and the reader's own prelude `processp' says so -- but this
file's commentary defers network processes, and
`emacs-process-builtins' force-installs `emacs-process-processp' over
the prelude's on the standalone reader.  Without this arm that swap
made `processp' answer nil for a listener, so the prelude's
`process-put' / `process-get' signalled `wrong-type-argument processp'
and anvil's socket daemon died the moment it bound one (measured
2026-09-04, Linux and Windows)."
  (and (vectorp object)
       (> (length object) 0)
       (eq (aref object 0) emacs-process--network-tag)))

(defun emacs-process--process-object-p (object)
  "Return non-nil when OBJECT is a process object owned here."
  (or (emacs-process--fallback-process-p object)
      (emacs-process--native-process-p object)
      (emacs-process--network-process-p object)))

(defun emacs-process--event-process-p (object)
  "Return non-nil when OBJECT belongs to the saved event-process owner."
  (let ((predicate (get 'processp 'emacs-process-events--event-owner)))
    (and (functionp predicate) (funcall predicate object))))

(defun emacs-process--event-process-list ()
  "Return the process list from the saved event-process owner, if loaded."
  (let ((owner (get 'process-list 'emacs-process-events--event-owner)))
    (if (functionp owner) (funcall owner) nil)))

(defun emacs-process--event-status-reference (argument)
  "Resolve the process named by status ARGUMENT without changing its owner."
  (cond
   ((stringp argument) (and (fboundp 'get-process) (get-process argument)))
   ((or (bufferp argument) (null argument))
    (let ((buffer (if (null argument) (current-buffer) argument))
          (found nil))
      (catch 'found
        (dolist (process (process-list))
          (when (eq (process-buffer process) buffer)
            (setq found process)
            (throw 'found process))))
      found))
   (t argument)))

(defun emacs-process--event-delete-target (argument)
  "Resolve event-owned deletion ARGUMENT using the builtin resolver."
  (if (emacs-process--event-process-p argument)
      argument
    (when (and (or (stringp argument) (bufferp argument) (null argument))
               (fboundp 'emacs-process-builtins--resolve-process))
      (let ((target (condition-case nil
                        (emacs-process-builtins--resolve-process argument)
                      (error nil))))
        (and (emacs-process--event-process-p target) target)))))

(defun emacs-process--event-owner-for-call-p (sym args)
  "Return non-nil when saved event owner should handle SYM with ARGS.
Only `process-status' has the broader Emacs argument forms (name, buffer,
or nil); all other event operations require an event-owned process object."
  (and (functionp (get sym 'emacs-process-events--event-owner))
       (or (emacs-process--event-process-p (car args))
           ;; Strict object-only accessors must preserve the provider's
           ;; processp error for invalid arguments. Native, fallback, and
           ;; network processes stay with the facade's existing branches.
           (and (memq sym '(process-name process-buffer
                            process-query-on-exit-flag
                            set-process-query-on-exit-flag))
                (not (emacs-process--process-object-p (car args))))
           (and (eq sym 'process-status)
                (or (stringp (car args))
                    (bufferp (car args))
                    (null (car args)))
                (let ((target
                       (emacs-process--event-status-reference (car args))))
                  (or (null target)
                      (emacs-process--event-process-p target)
                      (emacs-process--native-process-p target)
                      (emacs-process--fallback-process-p target))))
           (and (eq sym 'delete-process)
                (emacs-process--event-delete-target (car args))))))

(defun emacs-process--core-owned-p (process)
  "Return non-nil for a native PROCESS this layer did not start.
Such a process belongs to the core process adapter: its filter, sentinel,
buffer and name live on the core plist, never in this layer's metadata."
  (and (emacs-process--native-process-p process)
       (not (emacs-process--native-metadata-cell process))))

(defun emacs-process--native-prop (process key)
  "Return PROCESS's KEY from this layer's metadata, or the core plist."
  (let ((adapter-name
         (and (eq key :name)
              (fboundp 'nelisp-process-adapter--name-entry)
              (nelisp-process-adapter--name-entry process))))
    (cond (adapter-name (cdr adapter-name))
          ((emacs-process--core-owned-p process)
           (process-get process key))
          (t (emacs-process--native-metadata process key)))))

(defun emacs-process--native-set-prop (process key value)
  "Set PROCESS's KEY in this layer's metadata, or on the core plist."
  (if (emacs-process--core-owned-p process)
      (process-put process key value)
    (emacs-process--native-set-metadata process key value))
  value)

(defun emacs-process--native-start-available-p ()
  "Return non-nil when native NeLisp async process start exists."
  (or (fboundp 'nelisp-process-start-process)
      (fboundp 'nelisp-process-start)))

(defun emacs-process--native-metadata-cell (process)
  "Return metadata cell for PROCESS."
  (assq process emacs-process--native-process-metadata))

(defun emacs-process--native-metadata (process key)
  "Return metadata KEY for PROCESS."
  (plist-get (cdr (emacs-process--native-metadata-cell process)) key))

(defun emacs-process--native-put-metadata (process plist)
  "Store PLIST metadata for PROCESS."
  (let ((cell (emacs-process--native-metadata-cell process)))
    (if cell
        (setcdr cell plist)
      (push (cons process plist) emacs-process--native-process-metadata)))
  process)

(defun emacs-process--native-set-metadata (process key value)
  "Set metadata KEY to VALUE for PROCESS."
  (let ((cell (emacs-process--native-metadata-cell process)))
    (if cell
        (setcdr cell (plist-put (cdr cell) key value))
      (emacs-process--native-put-metadata process (list key value))))
  value)

(defun emacs-process--native-status-code (process)
  "Return native integer status code for PROCESS."
  (cond ((and (fboundp 'emacs-process-posix--available-p)
              (emacs-process-posix--available-p))
         (emacs-process-posix--refresh process))
        ((fboundp 'nelisp-process-status) (nelisp-process-status process))
        (t 3)))

(defun emacs-process--native-status-symbol (process &optional published)
  "Return the status symbol for PROCESS, without reaping if PUBLISHED."
  (let ((code (if published
                  (let ((status (aref process 3)))
                    (if (and (= status 0)
                             (emacs-process--native-metadata process :stop-signal))
                        4 status))
                (emacs-process--native-status-code process))))
    (cond
     ((= code 0) 'run)
     ((= code 1) 'exit)
     ((= code 2) 'signal)
     ((= code 4) 'stop)
     (t 'closed))))

(defun emacs-process--native-exit-status (process)
  "Return native PROCESS exit status."
  (let ((status (emacs-process--native-status-code process)))
    (cond ((= status 0) 0)
          ((= status 4) (emacs-process--native-metadata process :stop-signal))
          (t (let ((code (if (fboundp 'nelisp-process-exit-status)
                            (nelisp-process-exit-status process) 0)))
               (if (and (= status 2) (>= code 128)) (- code 128) code))))))

(defun emacs-process--unique-name (name)
  "Return NAME, or NAME<N> when a live process already has it (GNU)."
  (if (not (and (stringp name) (fboundp 'process-list)))
      name
    ;; List the names once: `get-process' for every candidate rebuilds the
    ;; process list each time, which is cubic over many connections.
    (let ((taken (mapcar #'process-name (process-list)))
          (candidate name) (n 0))
      (while (member candidate taken)
        (setq n (1+ n) candidate (format "%s<%d>" name n)))
      candidate)))

(defun emacs-process--native-start (name buffer command filter sentinel
                                         &optional pty stderr encode)
  "Start native NeLisp COMMAND and attach Emacs metadata.
ENCODE, if non-nil, turns each program argument into the bytes the child gets."
  (let* ((name (emacs-process--unique-name name))
         (command (and command
                       (let ((program (emacs-process--resolve-program
                                       (car command))))
                         (cons program (emacs-process--image-args
                                        program (cdr command))))))
         (argv (if (and command encode)
                   (cons (car command) (mapcar encode (cdr command)))
                 command))
         (launcher (cond
                    ((fboundp 'nelisp-process-start-process)
                     'nelisp-process-start-process)
                    ((fboundp 'nelisp-process-start)
                     'nelisp-process-start)
                    (t nil)))
         (win-stderr nil)
         (process (and launcher command
                       (cond ((and (eq system-type 'windows-nt)
                                   (fboundp 'emacs-process-windows-spawn))
                              ;; Windows has no PTY and no /bin/sh: pipes only.
                              (if (emacs-process--fallback-buffer stderr)
                                  (let ((started
                                         (emacs-process-windows-spawn-separate
                                          argv (emacs-process--sync-cwd))))
                                    (setq win-stderr (cdr started))
                                    (car started))
                                (emacs-process-windows-spawn
                                 argv (emacs-process--sync-cwd))))
                             (pty (emacs-process-posix-spawn-pty
                                   argv stderr (emacs-process--call-process-cwd)
                                   (car (memq pty '(input output)))))
                             ((and (memq system-type '(gnu/linux darwin))
                                   (fboundp 'syscall-direct)
                                   (fboundp 'emacs-process-posix-spawn-pipe))
                              (emacs-process-posix-spawn-pipe
                               argv stderr (emacs-process--call-process-cwd)))
                             (t (apply launcher (emacs-process--cwd-command argv))))))
         (stderr-fd (and process (emacs-process--native-metadata process :stderr-fd)))
         (pty-master (and process (emacs-process--native-metadata process :pty-master)))
         (tty-name (and process (emacs-process--native-metadata process :tty-name)))
         (stdin-pipe (and process (emacs-process--native-metadata process :stdin-pipe)))
         (stdout-pipe (and process (emacs-process--native-metadata process :stdout-pipe)))
         (nonblocking-output (and process (emacs-process--native-metadata
                                           process :nonblocking-output)))
         (adaptive-mode (and (boundp 'process-adaptive-read-buffering)
                             process-adaptive-read-buffering))
         ;; Install the exit fd before the shared wait first sees the child.
         (pidfd (and process (eq system-type 'gnu/linux)
                     (boundp 'system-configuration)
                     (string-prefix-p "x86_64" system-configuration)
                     (fboundp 'syscall-direct)
                     (let ((pid (emacs-process--native-pid process)))
                       (and (integerp pid)
                            (ignore-errors (syscall-direct 434 pid 0 0 0 0 0)))))))
    (when process
      (emacs-process--native-put-metadata
       process
       (list :name name
             :buffer (emacs-process--fallback-buffer buffer)
             :command command
             :filter filter
             :sentinel sentinel
             :pty-master pty-master
             :tty-name tty-name
             :stdin-pipe stdin-pipe
             :stdout-pipe stdout-pipe
             :nonblocking-output nonblocking-output
             :stderr-fd stderr-fd
             :win-stderr win-stderr
             :stderr-buffer (emacs-process--fallback-buffer stderr)
             :stderr-pipe (and (fboundp 'nelisp-process-buffer-p)
                               (nelisp-process-buffer-p stderr)
                               stderr)
             :adaptive-read-mode adaptive-mode
             :pidfd (and (integerp pidfd) (>= pidfd 0) pidfd)
             :sentinel-fired nil
             :deleted nil))
      ;; A pipe process given as :stderr receives this child's error output
      ;; and is closed, sentinel and all, when the child ends.
      (when (and (fboundp 'nelisp-process-buffer-p)
                 (nelisp-process-buffer-p stderr))
        (process-put process :stderr-channel stderr)
        (nelisp-process-buffer-metadata-put stderr :owner process)))
    process))

(defun emacs-process--native-adaptive-note-read (process byte-count)
  "Update PROCESS adaptive-read state after a read of BYTE-COUNT bytes."
  (when (and (emacs-process--native-metadata process :adaptive-read-mode)
             (not (emacs-process--native-metadata process :sentinel-fired)))
    (let ((delay (or (emacs-process--native-metadata
                      process :adaptive-read-delay) 0)))
      (if (< byte-count 256)
          (when (< delay 70)
            (setq delay (+ delay 20)))
        (when (>= byte-count 4096)
          (setq delay (max 0 (- delay 10)))))
      (emacs-process--native-set-metadata process :adaptive-read-delay delay)
      (emacs-process--native-adaptive-pending process (> delay 0)))))

(defvar emacs-process--adaptive-skip-pending nil
  "Processes with adaptive output whose next general wait should defer it.")

(defvar emacs-process--adaptive-skip-current nil
  "Processes whose stdout fd is omitted in the current general wait cycle.")

(defun emacs-process--native-adaptive-pending (process pending)
  "Set PROCESS adaptive skip PENDING and maintain the fast global list."
  (emacs-process--native-set-metadata process :adaptive-skip-pending pending)
  (if pending
      (unless (memq process emacs-process--adaptive-skip-pending)
        (push process emacs-process--adaptive-skip-pending))
    (setq emacs-process--adaptive-skip-pending
          (delq process emacs-process--adaptive-skip-pending)))
  pending)

(defun emacs-process-adaptive-arm-general-wait ()
  "Arm the one-cycle stdout omission for pending general adaptive reads."
  (dolist (process emacs-process--adaptive-skip-pending)
    (emacs-process--native-set-metadata process :adaptive-skip-pending nil)
    (emacs-process--native-set-metadata process :adaptive-skip-this-wait t)
    (unless (memq process emacs-process--adaptive-skip-current)
      (push process emacs-process--adaptive-skip-current)))
  (setq emacs-process--adaptive-skip-pending nil))

(defun emacs-process-adaptive-current-p ()
  "Return non-nil when this general wait has an adaptive defer to honor."
  emacs-process--adaptive-skip-current)

(defun emacs-process-adaptive-clear-current ()
  "Clear one-cycle adaptive omission marks from the last wait."
  (dolist (process emacs-process--adaptive-skip-current)
    (emacs-process--native-set-metadata process :adaptive-skip-this-wait nil))
  (setq emacs-process--adaptive-skip-current nil))

(defun emacs-process-adaptive-wait-delay ()
  "Return the shortest adaptive delay for this general wait cycle."
  (let ((delay nil))
    (dolist (process emacs-process--adaptive-skip-current)
      (let ((value (or (emacs-process--native-metadata
                        process :adaptive-read-delay) 20)))
        (setq delay (if delay (min delay value) value))))
    (and delay (/ (min delay 50) 1000.0))))

(defun emacs-process--native-drain-output (process)
  "Drain native PROCESS output through its filter, or into its buffer."
  (let* ((observed nil) (chunk t)
         (buffer (emacs-process--native-metadata process :buffer))
         (filter (emacs-process--native-metadata process :filter))
         (adaptive-mode (emacs-process--native-metadata
                         process :adaptive-read-mode)))
    (unless (or (eq filter t)
                (emacs-process--native-metadata process :stdout-eof))
      (while (and (fboundp 'nelisp-process-read-output) chunk)
        (setq chunk (if (and (eq system-type 'windows-nt)
                             (fboundp 'emacs-process-windows-read))
                        ;; Never issue a blocking read on an empty pipe.
                        (emacs-process-windows-read process 4096)
                      ;; Raw bytes: decoding happens below.
                      (nelisp-process-read-output process 4096 t)))
        ;; Windows children write ANSI/OEM bytes with CRLF line ends; decode
        ;; incrementally, holding an incomplete trailing character.
        (when (and (eq system-type 'windows-nt)
                   (fboundp 'emacs-process-windows-decode-chunk))
          (when (and (null chunk)
                     (emacs-process-windows-flush-pending-p process))
            (setq chunk ""))
          (when (stringp chunk)
            (setq chunk (emacs-process-windows-decode-chunk process chunk))))
        (when (and (stringp chunk) (> (length chunk) 0))
          (when adaptive-mode
            (emacs-process--native-adaptive-note-read
             process (if (fboundp 'string-bytes) (string-bytes chunk)
                       (length chunk))))
          (setq observed t)
          (emacs-process--native-deliver
           process (emacs-process--native-decode process chunk) buffer filter))))
    observed))

(defun emacs-process--native-plain-p (chunk coding carry)
  "Non-nil if decoding CHUNK from CODING with state CARRY would not change it."
  (and (> (length chunk) 0)
       (= (length (aref carry 0)) 0)
       (if (memq coding '(binary no-conversion))
           ;; The bytes of the process are the text.
           (not (multibyte-string-p chunk))
         (and (memq coding '(utf-8-unix undecided-unix undecided))
              (not inhibit-eol-conversion)
              ;; ASCII without NUL, CR, SO, SI and ESC.
              (not (string-match-p "[^\001-\014\020-\032\034-\177]" chunk))))))

(defun emacs-process--native-decode (process chunk &optional last)
  "Decode CHUNK of PROCESS's standard output; LAST says it ends the output.
The coding system found is kept in the process and in
`last-coding-system-used', as process.c does."
  (if (not (fboundp 'emacs-process-coding-decode))
      chunk
    (if (and (eq system-type 'windows-nt)
             (fboundp 'emacs-process-windows-decode-chunk))
        (emacs-process-coding-convert
         chunk (car (emacs-process-coding-get process)) nil)
      (let* ((pair (emacs-process-coding-get process))
             (carry (or (emacs-process--native-metadata process :carry)
                        (let ((new (vector "" nil nil)))
                          (emacs-process--native-set-metadata process :carry new)
                          new)))
             (result (if (emacs-process--native-plain-p chunk (car pair) carry)
                         ;; Nothing to decode; only the end of line of
                         ;; `undecided' is found from the first newline.
                         (progn
                           (aset carry 2 t)
                           (cons chunk
                                 (if (and (eq (car pair) 'undecided)
                                          (string-search "\n" chunk))
                                     'undecided-unix
                                   (car pair))))
                       (emacs-process-coding-decode chunk (car pair) carry last))))
        (setq last-coding-system-used (cdr result))
        (unless (and (eq (car pair) (cdr result)) (cdr pair))
          (emacs-process--native-set-metadata
           process :coding
           (cons (cdr result)
                 (or (cdr pair)
                     (emacs-process-coding-with-eol (cdr result) 0)))))
        (car result)))))

(defun emacs-process--native-deliver (process chunk buffer filter)
  "Give the decoded CHUNK of PROCESS's output to FILTER or BUFFER."
  (when (> (length chunk) 0)
    (save-current-buffer
      (save-match-data
        (if (functionp filter)
            (let ((inhibit-quit t) (last-nonmenu-event t))
              (funcall filter process chunk))
          ;; GNU's default filter inserts at the process mark and
          ;; advances it.
          (if (and buffer (buffer-live-p buffer)
                   (fboundp 'nelisp-process-buffer-insert))
              (nelisp-process-buffer-insert process chunk)
            (when (and buffer (buffer-live-p buffer))
              (with-current-buffer buffer
                (goto-char (point-max))
                (insert chunk)))))))))

(defun emacs-process--native-flush-output (process)
  "Decode what is left of PROCESS's output now that it has ended."
  (let ((carry (emacs-process--native-metadata process :carry))
        (filter (emacs-process--native-metadata process :filter)))
    (when (and carry (> (length (aref carry 0)) 0) (not (eq filter t)))
      (emacs-process--native-deliver
       process (emacs-process--native-decode process "" t)
       (emacs-process--native-metadata process :buffer) filter))))

(defun emacs-process--native-drain-stderr (process)
  "Drain a separate nonblocking stderr pipe before the terminal sentinel.
The descriptor is independent of stdout readiness.  Close it at EOF or
explicit deletion, retaining NUL bytes and the requested buffer boundary."
  (let ((fd (emacs-process--native-metadata process :stderr-fd))
        (buffer (emacs-process--native-metadata process :stderr-buffer))
        ;; A pipe process given as :stderr receives the output itself.
        (pipe (emacs-process--native-metadata process :stderr-pipe))
        (observed (and (emacs-process--native-metadata process :win-stderr)
                       (emacs-process-windows-drain-stderr process))))
    (when (integerp fd)
      (let* ((owner (nl-ffi-memory-allocate 4096))
             (pointer (nl-ffi-memory-address owner)) (count 1))
        (unwind-protect
            (while (> count 0)
              (setq count (syscall-direct 0 fd pointer 4096 0 0 0))
              (cond
               ((> count 0)
                (setq observed t)
                (let ((chunk (ptr-read-bytes pointer count)))
                  (when (fboundp 'emacs-process-coding-decode)
                    (let ((carry (or (emacs-process--native-metadata
                                      process :stderr-carry)
                                     (let ((new (vector "" nil nil)))
                                       (emacs-process--native-set-metadata
                                        process :stderr-carry new)
                                       new))))
                      (setq chunk (car (emacs-process-coding-decode
                                        chunk
                                        (car (emacs-process-coding-get process))
                                        carry)))))
                  (cond
                   (pipe (nelisp-process-buffer-deliver pipe chunk))
                   ((and buffer (buffer-live-p buffer))
                    (with-current-buffer buffer
                      (let ((inhibit-read-only t))
                        (goto-char (point-max)) (insert chunk)))))))
               ((= count -4) (setq count 1)) ; EINTR
               ((= count -11))              ; EAGAIN: try at the next pump
               (t
                (syscall-direct 3 fd 0 0 0 0 0)
                (emacs-process--native-set-metadata process :stderr-fd nil)
                (when (< count 0) (error "Cannot read process stderr: %s" count))
                ;; GNU's stderr pipe process reports its end in the buffer.
                (when (and buffer (buffer-live-p buffer)
                           (stringp (emacs-process--native-metadata
                                     process :name)))
                  (with-current-buffer buffer
                    (let ((inhibit-read-only t))
                      (goto-char (point-max))
                      (insert (format "\nProcess %s stderr finished\n"
                                      (emacs-process--native-metadata
                                       process :name)))))))))
          (nl-ffi-memory-release owner))))
    observed))

(defun emacs-process--native-close-terminal-stderr (process)
  "Close PROCESS's separately drained stderr fd after terminal delivery."
  (when (emacs-process--native-metadata process :win-stderr)
    (emacs-process-windows-close-stderr process))
  (let ((fd (emacs-process--native-metadata process :stderr-fd)))
    (when (integerp fd)
      (if (and (fboundp 'emacs-process-posix--available-p)
               (emacs-process-posix--available-p))
          (emacs-process-posix--syscall 3 fd 0 0)
        (syscall-direct 3 fd 0 0 0 0 0))
      (emacs-process--native-set-metadata process :stderr-fd nil))))

(defun emacs-process--native-close-pidfd (process)
  "Close PROCESS's optional Linux pidfd after terminal delivery."
  (let ((fd (emacs-process--native-metadata process :pidfd)))
    (when (integerp fd)
      (syscall-direct 3 fd 0 0 0 0 0)
      (emacs-process--native-set-metadata process :pidfd nil))))

(defun emacs-process--native-close-terminal-stdio (process)
  "Close terminal PROCESS stdio while retaining its public exit state."
  (when (fboundp 'nelisp-process-delete)
    (let* ((status (emacs-process--native-status-code process))
           (vector-status (aref process 3))
           (exit-code (aref process 4)))
      ;; `nelisp-process-delete' closes both descriptors and marks its object
      ;; deleted. Restore the public terminal vector fields, as
      ;; `emacs-process--native-delete' does, while keeping facade metadata.
      (when (memq status '(1 2))
        (unwind-protect
            (nelisp-process-delete process)
          (aset process 3 vector-status)
          (aset process 4 exit-code))))))

(defun emacs-process--native-invoke-sentinel (process event &optional state)
  "Run one notification with the asynchronous callback dynamic context."
  (let ((sentinel (emacs-process--native-metadata process :sentinel))
        (inhibit-quit t) (last-nonmenu-event t)
        (deactivate-mark (and (boundp 'deactivate-mark) deactivate-mark)))
    (if (functionp sentinel)
        (save-current-buffer
          (save-match-data
            (condition-case err
                (funcall sentinel process event)
              (error (if (and (boundp 'debug-on-error) debug-on-error)
                         (signal (car err) (cdr err))
                       (if (and (boundp 'command-error-function)
                                (functionp command-error-function))
                           (funcall command-error-function err "error in process sentinel: " nil)
                         (message "error in process sentinel: %s"
                                  (error-message-string err))))))))
      (when (and (null sentinel)
                 (memq state '(stop exit signal))
                 (fboundp 'nelisp-process-adapter--insert-default-sentinel))
        (nelisp-process-adapter--insert-default-sentinel
         (emacs-process--native-prop process :buffer)
         (emacs-process--native-prop process :name)
         event)))))

(defun emacs-process--native-maybe-fire-sentinel (process)
  "Dispatch observed transitions without making a stop terminal."
  (let* ((status (emacs-process--native-status-symbol process))
         (events (emacs-process--native-metadata process :pending-status-events))
         (output-observed nil))
    ;; The native poller may reap a terminal wait itself. Cover that path,
    ;; while POSIX reference waits preserve every stop/continue transition.
    (when (and (null events) (memq status '(exit signal))
               (not (emacs-process--native-metadata process :sentinel-fired)))
      (setq events (list (cons status (aref process 4)))))
    (emacs-process--native-set-metadata process :pending-status-events nil)
    (dolist (entry events)
      (let* ((state (car entry)) (code (cdr entry))
             (event (cond ((memq state '(stop signal))
                           (require 'emacs-network-ffi)
                           (require 'nl-ffi)
                           (ffi:library emacs-network-ffi-libc-path)
                           (let* ((number (if (eq state 'stop) code (- code 128)))
                                  (pointer (nl-ffi--invoke
                                            'emacs-process-signal-message "strsignal"
                                            '(:sint32) :pointer (list number)))
                                  (text (if (and (integerp pointer) (> pointer 0))
                                            (nl-ffi-get-string pointer) "unknown")))
                             (concat (downcase (substring text 0 1))
                                     (substring text 1) "\n")))
                          ((eq state 'run) "run")
                          ((and (eq state 'exit) (= code 0)) "finished\n")
                          (t (format "exited abnormally with code %s\n" code)))))
        (when (memq state '(exit signal))
          (emacs-process--native-set-metadata process :sentinel-fired t)
          (unwind-protect
              (progn
                (when (emacs-process--native-drain-output process)
                  (setq output-observed t))
                (emacs-process--native-flush-output process)
                (when (emacs-process--native-drain-stderr process)
                  (setq output-observed t)))
            ;; An output filter can signal or quit while doing the final read.
            ;; Retire both descriptors even when that condition propagates.
            (ignore-errors
              (emacs-process--native-adaptive-pending process nil))
            (ignore-errors
              (emacs-process--native-close-terminal-stderr process))
            (ignore-errors
              (emacs-process--native-close-pidfd process))
            (ignore-errors
              (emacs-process--native-close-terminal-stdio process))
            ;; GNU retires an exited process from name/buffer/list lookup
            ;; before its sentinel, after all output filters have run. Keep
            ;; the object and metadata alive for callbacks and callers
            ;; holding its value. Honor the dynamic per-call policy.
            (when (or (not (boundp 'delete-exited-processes))
                      delete-exited-processes)
              (emacs-process--native-set-metadata process :registry-retired t))))
        (emacs-process--native-invoke-sentinel process event state)
        ;; A pipe process given as :stderr ends with its child, after the
        ;; child's own sentinel.
        (let ((pipe (and (memq state '(exit signal))
                         (emacs-process--native-metadata process :stderr-pipe))))
          (when pipe
            (emacs-process--native-set-metadata process :stderr-pipe nil)
            (nelisp-process-buffer-finish pipe)))
        ;; A core buffer pipe given as :stderr is closed (and notified) with
        ;; the terminal event, whichever layer observes it first.
        (when (and (memq state '(exit signal))
                   (fboundp 'nelisp-process-buffer-close-stderr)
                   (process-get process :stderr-channel))
          (nelisp-process-buffer-drain-stderr process)
          (nelisp-process-buffer-close-stderr process))))
    output-observed))

(defun emacs-process--native-adapter-terminal-delivery (process _status)
  "Claim adapter terminal delivery for PROCESS when this facade owns it."
  (when (and (emacs-process--native-process-p process)
             (emacs-process--native-metadata-cell process))
    (emacs-process--native-maybe-fire-sentinel process)
    ;; Ownership is independent of whether this call observed a new event.
    t))

(defun emacs-process--native-poll-event (process)
  "Return native PROCESS poll event as (READY EXITED EXIT-CODE), or nil."
  (when (fboundp 'nelisp-process-poll)
    (let ((event (ignore-errors (nelisp-process-poll process))))
      (cond
       ((and (vectorp event) (>= (length event) 3))
        (list (aref event 0) (aref event 1) (aref event 2)))
       ((and (consp event) (consp (cdr event)) (consp (cddr event)))
        event)
       (t nil)))))

(defun emacs-process--native-live-processes (&optional pump-only)
  "Return known native processes not marked deleted.
When PUMP-ONLY is non-nil, omit processes whose terminal sentinel has fired."
  (let ((processes nil))
    (dolist (cell emacs-process--native-process-metadata)
      (unless (or (plist-get (cdr cell) :deleted)
                  (if pump-only
                      (plist-get (cdr cell) :sentinel-fired)
                    (plist-get (cdr cell) :registry-retired)))
        (push (car cell) processes)))
    (nreverse processes)))

(defun emacs-process--native-accept (processes &optional adaptive-general-wait)
  "Drain output and sentinel events from PROCESSES.
ADAPTIVE-GENERAL-WAIT allows one pending read defer for unselected output."
  (let ((observed nil))
    (dolist (process processes)
      (when (and (emacs-process--native-process-p process)
                 (not (emacs-process--native-metadata
                       process :sentinel-fired)))
        ;; POSIX facade pipes are nonblocking. The read is the readiness
        ;; check, and the sentinel pump is the sole wait-status consumer.
        (let* ((event (unless (emacs-process--native-metadata
                               process :nonblocking-output)
                        (emacs-process--native-poll-event process)))
               (ready (and event (nth 0 event)))
               (defer (and adaptive-general-wait
                           (memq process emacs-process--adaptive-skip-pending))))
          (when (and (not defer)
                     (or (null event)
                         (and (integerp ready) (not (= ready 0)))))
            (when (emacs-process--native-drain-output process)
              (setq observed t)))
          ;; `native-maybe-fire-sentinel' drains the final output itself.
          ;; A second read after observing EXIT is always empty and used to
          ;; double the syscall count for one-output commands.
          (when (emacs-process--native-drain-stderr process)
            (setq observed t))
          (when (emacs-process--native-maybe-fire-sentinel process)
            (setq observed t)))))
    observed))

(defun emacs-process--native-delete (process)
  "Delete native PROCESS and mark metadata deleted."
  (emacs-process--native-adaptive-pending process nil)
  (emacs-process--native-close-pidfd process)
  (when (emacs-process--native-metadata process :win-stderr)
    (emacs-process-windows-close-stderr process))
  (let ((fd (emacs-process--native-metadata process :stderr-fd)))
    (when (integerp fd)
      (syscall-direct 3 fd 0 0 0 0 0)
      (emacs-process--native-set-metadata process :stderr-fd nil)))
  (let ((status (emacs-process--native-status-code process)))
    (emacs-process--native-set-metadata process :delete-status status)
    (emacs-process--native-set-metadata process :delete-exit-code (aref process 4)))
  (when (and (fboundp 'emacs-process-posix--available-p)
             (emacs-process-posix--available-p)
             (= (aref process 3) 0))
    ;; SIGTERM can remain pending forever in a stopped child, or be caught.
    (let* ((pid (emacs-process--native-pid process))
           (group (emacs-process-posix--syscall 121 pid 0 0)))
      (emacs-process-posix--signal (if (= group pid) (- group) pid) 'KILL)))
  (when (fboundp 'nelisp-process-close-stdin)
    (ignore-errors (nelisp-process-close-stdin process)))
  (when (fboundp 'nelisp-process-delete)
    (nelisp-process-delete process))
  ;; Cleanup closes descriptors and uses a private deleted state. Public
  ;; accessors and the sentinel retain the actual terminal process status.
  (let ((status (emacs-process--native-metadata process :delete-status)))
    (if (memq status '(0 4))
        (progn (aset process 3 2) (aset process 4 (+ 128 9)))
      (aset process 3 status)
      (aset process 4 (emacs-process--native-metadata process :delete-exit-code))))
  (emacs-process--native-set-metadata process :deleted t)
  (emacs-process--native-set-metadata process :pending-status-events nil)
  (emacs-process--native-maybe-fire-sentinel process)
  process)

(defun emacs-process--fallback-process-deleted-p (process)
  "Return non-nil when fallback PROCESS has been deleted."
  (and (emacs-process--fallback-process-p process)
       (aref process 8)))

(defun emacs-process--fallback-buffer (buffer)
  "Resolve BUFFER designator for fallback process output."
  (cond
   ((null buffer) nil)
   ((and (fboundp 'bufferp) (bufferp buffer)) buffer)
   ((and (stringp buffer) (fboundp 'get-buffer-create))
    (get-buffer-create buffer))
   (t buffer)))

(defun emacs-process--fallback-sentinel-event (status)
  "Return a process sentinel event string for exit STATUS."
  (if (and (integerp status) (= status 0))
      "finished\n"
    (format "exited abnormally with code %s\n" status)))

(defun emacs-process--fallback-make-process (&rest plist)
  "Create a fallback process object and run its command synchronously.

This is intentionally not the final async substrate.  It gives
standalone NeLisp a process-shaped object for APIs such as
`async-shell-command', `process-status', and process sentinels while
the lower event loop / pipe implementation is still being integrated."
  (let* ((name (or (plist-get plist :name) "process"))
         (buffer (emacs-process--fallback-buffer (plist-get plist :buffer)))
         (command (plist-get plist :command))
         (sentinel (plist-get plist :sentinel))
         (filter (plist-get plist :filter))
         (pid emacs-process--fallback-next-pid)
         (process (vector emacs-process--fallback-tag
                          name buffer command 'run nil filter sentinel
                          nil pid))
         (status 1))
    (setq emacs-process--fallback-next-pid
          (+ emacs-process--fallback-next-pid 1))
    (push process emacs-process--fallback-processes)
    (setq status
          (condition-case nil
              (if (and (consp command) (car command))
                  (apply #'emacs-process-call-process
                         (car command) nil buffer nil (cdr command))
                1)
            (error 1)))
    (aset process 4 'exit)
    (aset process 5 status)
    (when (functionp sentinel)
      (funcall sentinel process
               (emacs-process--fallback-sentinel-event status)))
    process))

(defun emacs-process--delegate-p (sym)
  "Return non-nil if SYM has a callable host binding distinct from us.
Avoids infinite recursion when the bridge has aliased the
unprefixed name to one of our substrate functions."
  (and (fboundp sym)
       (fboundp 'indirect-function)
       (let ((our-prefixed
              (intern-soft (concat "emacs-process-"
                                   (symbol-name sym)))))
         (or (null our-prefixed)
             (not (eq (indirect-function sym)
                      (indirect-function our-prefixed)))))))

(defun emacs-process--nelisp-delegate (sym)
  "Return the `nelisp-process' delegate for SYM, or nil."
  (let ((cell (assq sym emacs-process--nelisp-delegates))
        (found nil))
    ;; Only pull in `nelisp-process' when SYM is actually one we can
    ;; delegate (CELL non-nil) and no candidate is bound yet.  Without the
    ;; CELL guard an unmapped SYM (e.g. `make-process') would still trigger
    ;; the require, loading the vendor package and leaking its host-elisp
    ;; `nelisp-call-process'/`nelisp-make-process' globally -- which then
    ;; forms a delegation cycle in later tests.
    (when (and cell
               (not (catch 'available
                      (dolist (candidate (cdr cell))
                        (when (fboundp candidate)
                          (throw 'available t)))
                      nil)))
      (require 'nelisp-process nil t))
    (catch 'done
      (dolist (candidate (cdr cell))
        (when (fboundp candidate)
          (setq found candidate)
          (throw 'done nil))))
    found))

(defun emacs-process--delegate (sym args)
  "Apply SYM to ARGS through the host binding or standalone primitive.

Lookup order:
  1. host-mode + host has a non-shadow binding → apply host.
  2. a saved event-process owner recognizes the arguments → apply it.
  3. a standalone primitive is registered for SYM → dispatch.
  4. a loaded `nelisp-process' facade is available → dispatch.
  5. otherwise signal `emacs-process-not-implemented'.

Steps 2 and 3 are what let NeLisp replace the host primitive while
keeping this file as the Emacs-shaped compatibility boundary."
  (cond
   ;; Host mode: use the true native subr captured at load, never the live
   ;; unprefixed binding -- a bridge/preload may have aliased it to a wrapper
   ;; that re-enters this facade (infinite recursion).  Force-mode skips this.
   ((and (not (emacs-standalone-mode-p))
         (assq sym emacs-process--native-primitives))
    (apply (cdr (assq sym emacs-process--native-primitives)) args))
   ((and (not (emacs-standalone-mode-p))
         (emacs-process--delegate-p sym))
    (apply (indirect-function sym) args))
   ;; The event provider saves its raw bodies before installing merged
   ;; wrappers. Call that function cell directly; redispatching the public
   ;; name would re-enter this facade after a later builtins load.
   ((emacs-process--event-owner-for-call-p sym args)
    (apply (get sym 'emacs-process-events--event-owner)
           (if (eq sym 'delete-process)
               (cons (emacs-process--event-delete-target (car args))
                     (cdr args))
             args)))
   ((emacs-standalone-has-primitive-p sym)
    (emacs-standalone-call-primitive sym args))
   ((emacs-process--nelisp-delegate sym)
    (apply (emacs-process--nelisp-delegate sym) args))
   ((assq sym emacs-process--substrate-primitives)
    (apply (cdr (assq sym emacs-process--substrate-primitives)) args))
   (t (signal 'emacs-process-not-implemented (list sym)))))

;;;###autoload
(defun emacs-process-delegate (sym args)
  "Apply SYM to ARGS through the host binding or standalone primitive."
  (emacs-process--delegate sym args))

;;;; --- synchronous: call-process / call-process-region --------------

(defun emacs-process--standalone-capture-available-p ()
  "Return non-nil when the nelisp-process async capture primitives exist.
These (`nelisp-process-start' / `-wait' / `-read-output') let the
standalone reader run a child with its stdout on a pipe and read it
back -- which the synchronous `nelisp-process-call-process' facade does
not do (it returns only an exit code and leaks stdout to the parent)."
  (and (fboundp 'nelisp-process-start)
       (fboundp 'nelisp-process-wait)
       (fboundp 'nelisp-process-read-output)))

(defun emacs-process--destination-list-p (destination)
  "Return non-nil when DESTINATION is a `(REAL ERROR)' or `(:file F)' list.
A `nelisp-ec' buffer object is itself a cons cell, so a plain `consp' test
would misread it as a destination list."
  (and (consp destination)
       (not (memq (car destination) '(nelisp-ec-buffer buffer)))
       (not (and (fboundp 'bufferp) (bufferp destination)))))

(defun emacs-process--call-process-real-destination (destination)
  "Return the stdout destination part of call-process DESTINATION."
  (if (and (emacs-process--destination-list-p destination)
           (not (eq (car destination) :file)))
      (car destination)
    destination))

(defun emacs-process--call-process-stderr-destination (destination)
  "Return the stderr destination part of call-process DESTINATION, if any."
  (and (emacs-process--destination-list-p destination)
       (not (eq (car destination) :file))
       ;; GNU also takes the dotted pair (BUFFER . t), mixing stderr in.
       (let ((rest (cdr destination)))
         (if (consp rest) (car rest) rest))))

(defun emacs-process--buffer-by-name (name)
  "Return the buffer named NAME, creating it, in the current buffer layer.
When the session runs on the `nelisp-ec' buffer layer, `get-buffer-create'
can hand back a text-layer buffer that `set-buffer' rejects, so look the
name up in the ec registry (and create an ec buffer) instead."
  (if (and (fboundp 'nelisp-ec-buffer-p)
           (boundp 'nelisp-ec--buffers)
           (fboundp 'nelisp-ec-generate-new-buffer)
           (ignore-errors (nelisp-ec-buffer-p (current-buffer))))
      (or (cdr (assoc name nelisp-ec--buffers))
          (nelisp-ec-generate-new-buffer name))
    (get-buffer-create name)))

(defun emacs-process--call-process-target-buffer (destination)
  "Resolve the stdout buffer for call-process DESTINATION, or nil to discard.
Covers nil / 0 discard; t = current buffer; a buffer name string; a buffer
object; and list destinations via their stdout car.  `(:file FILE)' returns
nil because file output is handled separately."
  (let ((real (emacs-process--call-process-real-destination destination)))
    (cond
     ((null real) nil)
     ((eq real 0) nil)
     ((eq real t) (current-buffer))
     ((and (consp real) (eq (car real) :file)) nil)
     ((stringp real) (emacs-process--buffer-by-name real))
     ((and (fboundp 'bufferp) (bufferp real)) real)
     ((not (fboundp 'bufferp)) real)
     (t nil))))

(defun emacs-process--call-process-target-file (destination)
  "Resolve the stdout file for call-process DESTINATION, or nil."
  (let ((real (emacs-process--call-process-real-destination destination)))
    (and (consp real)
         (eq (car real) :file)
         (stringp (cadr real))
         (expand-file-name (cadr real)))))

(defun emacs-process--write-string-to-file (text file)
  "Write TEXT to FILE, replacing any existing contents."
  (cond
   ((fboundp 'nl-write-file)
    (nl-write-file file text))
   ((fboundp 'write-region)
    (with-temp-buffer
      (set-buffer-multibyte (multibyte-string-p text))
      (insert text)
      (write-region (point-min) (point-max) file nil 'silent)))
   (t
    (signal 'emacs-process-not-implemented (list 'write-region)))))

(defun emacs-process--call-in-buffer (buffer function)
  "Call FUNCTION with BUFFER current, then restore the previous buffer.
Deliberately built from `current-buffer' / `set-buffer' functions instead of
the `with-current-buffer' macro: those functions are resolved at call time,
so this stays correct when a bridge later swaps the session to the
`nelisp-ec' buffer layer (a macro expanded earlier would still bind the
text-layer current buffer and fail with `wrong-type-argument arrayp')."
  (let ((old (current-buffer)))
    (unwind-protect
        (progn (set-buffer buffer)
               (funcall function))
      ;; `buffer-live-p' may signal `wrong-type-argument' when OLD belongs
      ;; to a different buffer layer than the active predicate; in that case
      ;; assume it is live and let `set-buffer' report a real failure.
      (when (condition-case nil
                (buffer-live-p old)
              (wrong-type-argument t))
        (set-buffer old)))))

(defun emacs-process--insert-call-process-output (destination output)
  "Insert or write call-process OUTPUT according to DESTINATION."
  (let ((target (emacs-process--call-process-target-buffer destination))
        (file (emacs-process--call-process-target-file destination)))
    (cond
     (file (emacs-process--write-string-to-file output file))
     (target
      (emacs-process--call-in-buffer target (lambda () (insert output)))))))

(defun emacs-process--program-name-absolute-p (program)
  "Return non-nil when PROGRAM already names a path."
  (and (stringp program)
       (or (string-match-p "/" program)
           (and (eq system-type 'windows-nt)
                (string-match-p "\\\\" program))
           (and (> (length program) 1)
                (eq (aref program 1) ?:)))))

(defun emacs-process--resolve-program (program)
  "Resolve PROGRAM through `exec-path' for standalone process primitives."
  (cond
   ((not (stringp program)) program)
   ((and (eq system-type 'windows-nt)
         (fboundp 'emacs-process-windows-find-program))
    (or (emacs-process-windows-find-program program) program))
   ((emacs-process--program-name-absolute-p program) program)
   ((fboundp 'executable-find)
    (or (executable-find program) program))
   ((boundp 'exec-path)
    (catch 'found
      (dolist (dir exec-path)
        (let ((candidate (concat (if (and (> (length dir) 0)
                                          (= (aref dir (1- (length dir))) ?/))
                                     dir
                                   (concat dir "/"))
                                 program)))
          (when (and (fboundp 'file-executable-p)
                     (file-executable-p candidate))
            (throw 'found candidate))
          (when (and (not (fboundp 'file-executable-p))
                     (fboundp 'file-exists-p)
                     (file-exists-p candidate))
            (throw 'found candidate))))
      program))
   (t program)))

(defun emacs-process--call-process-cwd ()
  "Return the directory the child process should run in, or nil.

Real Emacs `call-process' runs the subprocess with `default-directory'
as its working directory.  The standalone reader's process-start
primitives spawn in the parent's own cwd instead, so a caller that
let-binds `default-directory' (e.g. Magit running git inside a
repository that is not the parent's cwd) silently executes in the wrong
directory.  Returns nil when no chdir is needed (no usable
`default-directory', or it is not a local absolute path this simple
shell wrapper can handle).  As GNU callproc.c `get_current_directory'
does, the directory is expanded first, so ~/... works."
  (let ((dir (and (boundp 'default-directory)
                  (stringp default-directory)
                  (> (length default-directory) 0)
                  (expand-file-name default-directory))))
    (and dir
         (> (length dir) 0)
         (= (aref dir 0) ?/)
         dir)))

(defun emacs-process--sync-cwd ()
  "Resolve and validate the local working directory for a synchronous child."
  (when (stringp default-directory)
    (let* ((directory (expand-file-name
                       (if (fboundp 'unhandled-file-name-directory)
                           (or (unhandled-file-name-directory default-directory)
                               "~")
                         default-directory)))
           (directory (if (and (> (length directory) 1)
                               (eq (aref directory 0) ?/)
                               (eq (aref directory 1) ?:))
                          (substring directory 2)
                        directory))
           ;; Like GNU file_accessible_directory_p, probe DIR/. in one
           ;; syscall.  This checks search permission and preserves errno.
           (status (if (and (eq system-type 'gnu/linux)
                            (fboundp 'nelisp--syscall-path-int))
                       (nelisp--syscall-path-int
                        21 (concat directory
                                   (if (eq (aref directory (1- (length directory)))
                                           ?/)
                                       "." "/."))
                        0)
                     (cond ((file-accessible-directory-p directory) 0)
                           ((file-directory-p directory) -13)
                           ((file-exists-p directory) -20)
                           (t -2)))))
      (unless (= status 0)
        (let ((failure
               (pcase status
                 (-2 '(file-missing "No such file or directory"))
                 (-13 '(permission-denied "Permission denied"))
                 (-20 '(file-error "Not a directory"))
                 (-36 '(file-error "File name too long"))
                 (-40 '(file-error "Too many levels of symbolic links"))
                 (_ (list 'file-error (format "Unknown error %d" (- status)))))))
          (signal (car failure)
                  (list "Setting current directory" (cadr failure)
                        default-directory))))
      directory)))

(defun emacs-process--environment-command (command)
  "Return COMMAND wrapped so the child gets `process-environment'.
The native process start passes on the startup environment, so a
different one is spelled out to env(1).  As in GNU callproc.c the first
entry for a variable wins and an entry without `=' unsets it."
  (if (or (eq system-type 'windows-nt)
          (not (boundp 'nelisp--initial-environment))
          (equal process-environment nelisp--initial-environment))
      command
    (let ((entries process-environment)
          (seen nil)
          (result nil))
      (while (and (consp entries) (stringp (car entries)))
        (let* ((entry (pop entries))
               (equals (string-search "=" entry))
               (name (if equals (substring entry 0 equals) entry)))
          (unless (or (equal name "") (member name seen))
            (push name seen)
            (when equals (push entry result)))))
      (append (list "/usr/bin/env" "-i") (nreverse result) command))))

(defun emacs-process--call-process-command (program infile destination args cwd)
  "Build the synchronous child argv, using one shell for fd setup and CWD.
The process-start pipe already merges stderr into stdout.  Directory and
redirection paths are positional parameters, so the shell does not parse them."
  (let* ((stderr (emacs-process--call-process-stderr-destination destination))
         (redirect-error
          (or (stringp stderr)
              (null destination)
              (eq destination 0)
              (and (emacs-process--destination-list-p destination)
                   (not (eq (car destination) :file))
                   (null stderr))))
         (discard (eq destination 0))
         (command (emacs-process--environment-command (cons program args))))
    (if (or cwd infile redirect-error discard)
        (append
         (list emacs-process-shell-file-name
               emacs-process-shell-command-switch
               (concat
                ;; Redirect stderr before chdir and stdin setup, as the
                ;; previous outer stderr wrapper did.
                (when redirect-error "exec 2>\"$1\"; shift; ")
                (when cwd "cd \"$1\" || exit 127; shift; ")
                (when infile "exec <\"$1\"; shift; ")
                (when discard "exec >/dev/null; ")
                "exec \"$@\"")
               "emacs-process-call-process")
         (when redirect-error
           (list (if (stringp stderr) (expand-file-name stderr) "/dev/null")))
         (when cwd (list cwd))
         (when infile (list infile))
         command)
      command)))

(defun emacs-process--cwd-command (command)
  "Return COMMAND wrapped so the child starts in `default-directory'.
Return COMMAND unchanged when no chdir is needed (see
`emacs-process--call-process-cwd').  The directory and the command are
passed as argv values, never interpolated into shell code."
  (let ((cwd (emacs-process--call-process-cwd)))
    (if cwd
        (append (list emacs-process-shell-file-name
                      emacs-process-shell-command-switch
                      ;; 127 mirrors the shell's own "cannot execute"
                      ;; convention; real Emacs signals a file-error when
                      ;; default-directory does not exist, and a nonzero
                      ;; code is the nearest honest equivalent this
                      ;; exit-code-only path can express.
                      "cd \"$1\" || exit 127; shift; exec \"$@\""
                      "emacs-process-call-process-cwd"
                      cwd)
                command)
      command)))

(defun emacs-process--startup-environment-p ()
  "Return non-nil if inheriting the startup environment suffices."
  (and (boundp 'nelisp--initial-environment)
       (equal process-environment nelisp--initial-environment)
       (or (not (boundp 'initial-environment))
           (equal initial-environment nelisp--initial-environment))
       (not (stringp (ignore-errors (frame-parameter nil 'display))))))

(defun emacs-process--standalone-run (program infile destination args)
  "Run PROGRAM with ARGS synchronously via the nelisp-process async
primitives, capturing stdout (and stderr per call-process
DESTINATION).  Returns (EXIT-CODE . OUTPUT-STRING) without inserting.

This is the standalone-reader path that gives `call-process' real output
capture: the synchronous `nelisp-process-call-process' facade only
returns an exit code and leaks the child's stdout to the parent.

INFILE and a changed CWD use an argv-only shell wrapper. The child gets
EOF on its stdin pipe whenever there is no input file.

On Linux x86-64 use a blocking pipe and drain it before waiting, so the
child can write more than the pipe capacity. Other platforms use their
existing wait and drain order.  Windows has its own backend."
  (if (and (eq system-type 'windows-nt)
           (fboundp 'emacs-process-windows-run))
      (emacs-process-windows-run program infile destination args)
  (let* ((cwd (emacs-process--sync-cwd))
         (spawn-directory cwd)
         (same-directory
          (and cwd (eq system-type 'gnu/linux)
               (fboundp 'nelisp--syscall-readlink)
               (let ((directory (directory-file-name cwd)))
                 (equal directory (nelisp--syscall-readlink "/proc/self/cwd")))))
         ;; Preserve the shell fallback's old PWD correction. The spawn
         ;; candidate can use the OS cwd independently of process-environment.
         (fallback-cwd
          (if (and same-directory
                   (equal (directory-file-name cwd) (getenv "PWD")))
              nil cwd))
         ;; Resolve once and preserve GNU's permission error for non-executables.
         (program (emacs-process--resolve-required-program program))
         ;; The native pipe already provides merged output. With libc's
         ;; optional addchdir_np action it also handles a nested default
         ;; directory without a shell. The spawn path still requires direct
         ;; execution, default stdin and merged output; all other cases keep
         ;; the established pipe backend and its redirection behavior.
         ;; The callers decode the bytes the child wrote.
         (raw t)
         (discard-stderr
          (and (emacs-process--destination-list-p destination)
               (not (eq (car destination) :file))
               (null (emacs-process--call-process-stderr-destination destination))))
         (fast-proc
          (and (null infile) cwd
               (or (not (emacs-process--destination-list-p destination))
                   discard-stderr)
               (fboundp 'emacs-process-posix-spawn-capture)
               (funcall 'emacs-process-posix-spawn-capture
                        program args spawn-directory discard-stderr
                        (not same-directory))))
         (proc (or fast-proc
                   (let ((command (emacs-process--call-process-command
                                   program infile destination args
                                   fallback-cwd)))
                     ;; The spawn path builds the child's environment from
                     ;; `process-environment'; `nelisp-process-start' hands
                     ;; on the one this process started with.
                     (or (and (fboundp 'emacs-process-posix-spawn-capture)
                              (funcall 'emacs-process-posix-spawn-capture
                                       (car command) (cdr command)
                                       spawn-directory nil
                                       (not same-directory)))
                         (apply #'nelisp-process-start command))))))
      (unwind-protect
          (progn
            (when (fboundp 'nelisp-process-close-stdin)
              (nelisp-process-close-stdin proc))
            (let* ((blocking
                    (and (or (eq system-type 'darwin)
                             (and (eq system-type 'gnu/linux)
                                  (string-prefix-p "x86_64" system-configuration)))
                         (emacs-process--native-process-p proc)
                         (let* ((fd (aref proc 2))
                                (flags (syscall-direct 72 fd 3 0 0 0 0)))
                           ;; fcntl(F_GETFL), then F_SETFL without O_NONBLOCK.
                           (and (>= flags 0)
                                (= 0 (syscall-direct
                                      72 fd 4 (logand flags (lognot 2048)) 0 0 0))))))
                   (rc (unless blocking (nelisp-process-wait proc)))
                   (chunks nil)
                   chunk)
              (while (setq chunk (nelisp-process-read-output proc 8192 raw))
                (push chunk chunks))
              (when blocking (setq rc (nelisp-process-wait proc)))
              (when (and (emacs-process--native-process-p proc)
                         (= (emacs-process--native-status-code proc) 2))
                (setq rc (- (emacs-process--native-exit-status proc))))
              (cons (if (integerp rc) rc 0)
                    (if (cdr chunks) (apply #'concat (nreverse chunks))
                      (or (car chunks) "")))))
        (when (fboundp 'nelisp-process-delete)
          (nelisp-process-delete proc))
        ;; A child spawned here leaves a metadata record; kept, it stays a
        ;; wait source that can never report, and a later untimed
        ;; `accept-process-output' does not return.
        (let ((cell (emacs-process--native-metadata-cell proc)))
          (when cell
            (setq emacs-process--native-process-metadata
                  (delq cell emacs-process--native-process-metadata))))))))

(defun emacs-process--result-value (status)
  "STATUS as `call-process' reports it (the NeLisp core names signals)."
  (if (fboundp 'nelisp-process-result-value)
      (nelisp-process-result-value status)
    status))

(defun emacs-process--standalone-call-process (program infile destination args)
  "Run PROGRAM synchronously and insert its output per DESTINATION.
Return the exit code, the signal's description for a signalled child, or
nil for DESTINATION 0, as GNU does.  See `emacs-process--standalone-run'
for the capture mechanism."
  (when (fboundp 'emacs-process-builtins-check-call-arguments)
    (emacs-process-builtins-check-call-arguments program infile destination args))
  (when (and args (fboundp 'emacs-process-coding-encode-arguments))
    (setq args (emacs-process-coding-encode-arguments
                (list 'call-process program infile destination nil) args)))
  (when infile
    ;; GNU callproc.c expands INFILE and opens it before forking.
    (setq infile (expand-file-name infile))
    (unless (file-readable-p infile)
      (signal (if (file-exists-p infile) 'permission-denied 'file-missing)
              (list "Opening process input file"
                    (if (file-exists-p infile)
                        "Permission denied"
                      "No such file or directory")
                    infile))))
  (cond
   ((eq (emacs-process--call-process-real-destination destination) 0)
    (let* ((cwd (emacs-process--sync-cwd))
           (program (emacs-process--resolve-required-program program))
           (command (if (eq system-type 'windows-nt)
                        (cons program args)
                      (emacs-process--call-process-command
                       program (or infile "/dev/null") 0 args cwd))))
      (emacs-process--native-set-metadata
       (make-process :name "call-process" :command command
                     :connection-type 'pipe
                     :sentinel (lambda (process _event)
                                 (unless (process-live-p process)
                                   (delete-process process)))
                     :noquery t)
       :unlisted t)
      nil))
   ((and (null infile) (null destination) (eq system-type 'gnu/linux)
         (fboundp 'nelisp--process-redirection)
         (fboundp 'nelisp-process-call-process))
    (let* ((cwd (emacs-process--sync-cwd))
           (program (emacs-process--resolve-required-program program))
           (pwd (getenv "PWD"))
           (change-pwd (and pwd cwd (not (equal (directory-file-name cwd) pwd)))))
      (cond
       ((and change-pwd (emacs-process--startup-environment-p))
        ;; The shell corrects PWD using the startup environment. Let the
        ;; status-only backend discard the output without building an envp.
        (let ((command (emacs-process--call-process-command program nil nil args cwd))
              (redirect (nelisp--process-redirection "/dev/null" t nil)))
          (emacs-process--result-value
           (apply #'nelisp-process-call-process
                  (car command) "/dev/null" redirect nil (cdr command)))))
       (change-pwd (emacs-process--result-value
                    (car (emacs-process--standalone-run program nil nil args))))
       (t
        (emacs-process--result-value
         (or (and cwd pwd (fboundp 'emacs-process-posix-spawn-discard)
                  (fboundp 'nelisp--syscall-readlink)
                  (equal pwd (nelisp--syscall-readlink "/proc/self/cwd"))
                  (emacs-process-posix-spawn-discard program args))
             (let ((redirect (nelisp--process-redirection "/dev/null" t cwd)))
               (apply #'nelisp-process-call-process program "/dev/null" redirect nil args))))))))
   (t
    (let* ((result (emacs-process--standalone-run
                    program infile destination args))
           (out (cdr result)))
      (setq out (emacs-process--decode-call-output
                 out program infile destination args))
      (when (> (length out) 0)
        (emacs-process--insert-call-process-output destination out))
      (emacs-process--result-value (car result))))))

(defun emacs-process--decode-call-output (output program infile destination args)
  "Decode the OUTPUT bytes of PROGRAM for DESTINATION, as callproc.c does.
INFILE and ARGS are the rest of the `call-process' arguments.  Output that
goes to a file or nowhere is left alone."
  (let ((target (and (not (emacs-process--call-process-target-file destination))
                     (emacs-process--call-process-target-buffer destination))))
    (if (or (not target)
            (not (fboundp 'emacs-process-coding-decode))
            (and (eq system-type 'windows-nt)
                 (not coding-system-for-read)))
        output
      (let* ((coding (emacs-process-coding-choose
                      'decode coding-system-for-read 'call-process
                      (append (list program infile destination nil) args)))
             (unibyte (not (emacs-process--call-in-buffer
                            target (lambda () enable-multibyte-characters))))
             (result nil))
        (check-coding-system coding)
        (when (and unibyte coding)
          (setq coding (emacs-process-coding-raw-text coding)))
        (setq result (emacs-process-coding-decode output coding nil t))
        (setq last-coding-system-used (cdr result))
        (car result)))))

(defun emacs-process-capture-output (program args)
  "Run PROGRAM with ARGS; return (EXIT-CODE . OUTPUT-STRING).
Stderr is mixed into OUTPUT like `call-process' with DESTINATION t.  This
never touches a buffer, so it is independent of the active buffer layer.
Requires the standalone capture primitives; otherwise it falls back to a
temporary buffer and `call-process'."
  (if (and (emacs-standalone-mode-p)
           (emacs-process--standalone-capture-available-p))
      (let ((result (emacs-process--standalone-run program nil t args)))
        (when (and (fboundp 'emacs-process-coding-decode)
                   (not (eq system-type 'windows-nt)))
          (setcdr result
                  (car (emacs-process-coding-decode
                        (cdr result)
                        (emacs-process-coding-choose
                         'decode coding-system-for-read 'call-process
                         (append (list program nil t nil) args))
                        nil t))))
        result)
    (let ((buffer (generate-new-buffer \" *process-capture*\"))
          (rc nil)
          (out \"\"))
      (unwind-protect
          (progn
            (setq rc (apply #'emacs-process-call-process
                            program nil buffer nil args))
            (setq out (emacs-process--call-in-buffer
                       buffer
                       (lambda ()
                         (buffer-substring-no-properties
                          (point-min) (point-max))))))
        (kill-buffer buffer))
      (cons rc out))))

(defun emacs-process--resolve-required-program (program)
  "Resolve PROGRAM or signal the GNU `call-process' search error."
  (unless (stringp program)
    (signal 'wrong-type-argument (list 'stringp program)))
  (if (and (eq system-type 'windows-nt)
           (fboundp 'emacs-process-windows-find-program))
      (or (emacs-process-windows-find-program program)
          (signal 'file-missing
                  (list "Searching for program"
                        "No such file or directory" program)))
    (let ((absolute (emacs-process--program-name-absolute-p program))
          (found nil))
      (cond
       (absolute
        (when (and (file-exists-p program) (file-executable-p program)
                   (not (file-directory-p program)))
          (setq found program)))
       (t
        (setq found (and (fboundp 'executable-find) (executable-find program)))
        (when (and found (file-directory-p found))
          (setq found nil))
        (when (and (not found) (not (fboundp 'executable-find)))
          (let ((fallback (emacs-process--resolve-program program)))
            (when (and fallback (file-executable-p fallback)
                       (not (file-directory-p fallback)))
              (setq found fallback))))))
      (or found
          (emacs-process--program-search-error program absolute)))))

(defun emacs-process--program-search-error (program absolute)
  "Signal why no file for PROGRAM can be run, as lread.c `openp' finds it.
ABSOLUTE says that PROGRAM is not searched for along `exec-path'.  The
last file that exists but cannot be run decides the error."
  (let ((failure nil))
    (dolist (directory (if absolute '(nil) exec-path))
      (let ((file (if directory (expand-file-name program directory) program)))
        (when (file-exists-p file)
          (cond ((not (file-executable-p file)) (setq failure 'denied))
                ((file-directory-p file) (setq failure 'directory))))))
    (signal (cond ((eq failure 'denied) 'permission-denied)
                  ((eq failure 'directory) 'file-error)
                  (t 'file-missing))
            (list "Searching for program"
                  (cond ((eq failure 'denied) "Permission denied")
                        ((eq failure 'directory) "Is a directory")
                        (t "No such file or directory"))
                  program))))

(defvar emacs-process--region-input-counter 0
  "Counter used to name `call-process-region' temporary input files.")

(defun emacs-process--region-pid ()
  "Return a pid-like number for temporary file names."
  (if (fboundp 'emacs-pid) (emacs-pid) 0))

(defun emacs-process--standalone-call-process-region
    (start end program delete destination display args)
  "Standalone `call-process-region': feed START..END (or string START) to PROGRAM.
The region text is written to a temporary file used as INFILE.  When DELETE
is non-nil the region is deleted first, as in GNU; output is then inserted
per DESTINATION at point."
  (ignore display)
  (save-match-data
    (let* ((text (cond ((stringp start) start)
                     ((null start) (buffer-substring-no-properties
                                    (point-min) (point-max)))
                     (t (buffer-substring-no-properties start end))))
         (file (expand-file-name
                (concat "emacs-process-region-"
                        (number-to-string (emacs-process--region-pid))
                        "-"
                        (number-to-string
                         (setq emacs-process--region-input-counter
                               (1+ emacs-process--region-input-counter))))
                (or (and (boundp 'temporary-file-directory)
                         temporary-file-directory)
                    "/tmp/")))
         (rc nil))
    ;; callproc.c looks up no coding system for empty input.
    (when (and (> (length text) 0)
               (fboundp 'emacs-process-coding-encode-region-text))
      (setq text (emacs-process-coding-encode-region-text
                  text (append (list start end program delete destination nil)
                               args))))
    (when (and delete (not (stringp start)))
      (if (null start)
          (delete-region (point-min) (point-max))
        (delete-region start end)))
    (emacs-process--write-string-to-file text file)
    (unwind-protect
        (setq rc (emacs-process--standalone-call-process
                  program file destination args))
      (when (file-exists-p file)
        (delete-file file)))
    rc)))

(defun emacs-process--image-args (program args)
  "Return ARGS for starting PROGRAM, with this session's runtime image.
When PROGRAM is the running executable, the session was started from an
image with `--cold-load-from' and ARGS ask for `--batch', the child starts
from the same image, as GNU's dumped Emacs does."
  (let ((self nil) (dump nil) (flags nil))
    (when (and (stringp program) (string-search "/" program)
               (member "--batch" args)
               (not (member "--cold-load-from" args))
               (fboundp 'nelisp--syscall-readlink))
      (setq self (nelisp--syscall-readlink "/proc/self/exe"))
      (when (and self (equal (file-truename program) (file-truename self)))
        (setq dump (cadr (member "--cold-load-from"
                                 (split-string
                                  (or (nelisp--syscall-read-file
                                       "/proc/self/cmdline" t)
                                      "")
                                  "\0" t))))))
    (if (not dump)
        args
      ;; The reinitialization is an action: it follows the options and
      ;; `-L', and comes before the first action of ARGS.
      (while (and args (string-prefix-p "-" (car args))
                  (not (member (car args) '("--eval" "--load" "-l" "-f" "--"))))
        (when (and (member (car args) '("-L" "--directory")) (cdr args))
          (push (car args) flags)
          (setq args (cdr args)))
        (push (car args) flags)
        (setq args (cdr args)))
      (append (list "--cold-load-from"
                    (expand-file-name
                     dump (nelisp--syscall-readlink "/proc/self/cwd")))
              (nreverse flags)
              (list "--eval" "(nemacs-runtime-dump-reinit)")
              args))))
(defun emacs-process-call-process (program &optional infile destination
                                           display &rest args)
  "Synchronous program execution.  See `call-process' for semantics.

On the standalone reader, when the nelisp-process async capture
primitives are available, route through
`emacs-process--standalone-call-process' so stdout is actually captured
into DESTINATION.  INFILE is supported through a small shell redirection
wrapper because the reader primitive surface does not yet expose direct
child-stdin redirection.

Otherwise, when no host binding and no standalone primitive exists,
degrade GRACEFULLY: return a non-zero exit code (1, = \"program failed\")
instead of signalling `emacs-process-not-implemented'.  Load-time
feature/tool detection in vendor packages (e.g. org.el probing for
external tools via `(eq 0 (call-process ...))') then treats the tool as
unavailable and proceeds, rather than aborting the whole load."
  (when (fboundp 'nelisp--check-processes)
    (nelisp--check-processes program))
  (if (and (emacs-standalone-mode-p)
           (emacs-process--standalone-capture-available-p))
      (emacs-process--standalone-call-process
       program infile destination (emacs-process--image-args program args))
    (condition-case nil
        (emacs-process--delegate 'call-process
                                 (cons program (cons infile (cons destination
                                                                  (cons display args)))))
      (emacs-process-not-implemented 1))))

(defun emacs-process-call-process-region (start end program &optional
                                                delete buffer display
                                                &rest args)
  "Synchronous program execution with input from a buffer region."
  ;; The NeLisp runtime binds `make-process' to a native subr, which fools
  ;; the standalone heuristic; without a host `call-process-region' the
  ;; delegate below would re-enter this function, so trust `nelisp--repr'.
  (if (and (or (emacs-standalone-mode-p) (fboundp 'nelisp--repr))
           (emacs-process--standalone-capture-available-p))
      (emacs-process--standalone-call-process-region
       start end program delete buffer display args)
  (emacs-process--delegate 'call-process-region
                           (append (list start end program delete buffer display)
                                   args))))

(defun emacs-process--find-file-name-handler (filename operation)
  "Return file-name handler for FILENAME and OPERATION, if any."
  (cond
   ((fboundp 'find-file-name-handler)
    (find-file-name-handler filename operation))
   ((and (boundp 'file-name-handler-alist)
         file-name-handler-alist
         (stringp filename))
    (catch 'handler
      (dolist (entry file-name-handler-alist)
        (when (and (consp entry)
                   (functionp (cdr entry))
                   (string-match-p (car entry) filename)
                   (not (and (boundp 'inhibit-file-name-handlers)
                             (memq (cdr entry) inhibit-file-name-handlers))))
          (throw 'handler (cdr entry))))
      nil))
   (t nil)))

(defun emacs-process--process-file-handler-filename (program infile destination)
  "Return the first filename whose handler should receive `process-file'."
  (cond
   ((and (stringp program)
         (emacs-process--find-file-name-handler program 'process-file))
    program)
   ((and (stringp infile)
         (emacs-process--find-file-name-handler infile 'process-file))
    infile)
   ((and (consp destination)
         (eq (car destination) :file)
         (stringp (cadr destination))
         (emacs-process--find-file-name-handler (cadr destination)
                                                'process-file))
    (cadr destination))
   (t nil)))

(defun emacs-process-process-file (program &optional infile destination
                                           display &rest args)
  "Run PROGRAM synchronously, with file-name-handler dispatch.
This implements the local `process-file' case by delegating to
`emacs-process-call-process'.  Remote handlers such as Tramp get the first
chance to handle the operation, matching the `files.el' convention."
  (let* ((handler-file
          (emacs-process--process-file-handler-filename
           program infile destination))
         (handler (and handler-file
                       (emacs-process--find-file-name-handler
                        handler-file 'process-file))))
    (if handler
        (apply handler 'process-file program infile destination display args)
      (if (and (or (emacs-standalone-mode-p) (fboundp 'nelisp--repr))
               (fboundp 'call-process))
          (apply #'call-process program infile destination display args)
        (apply #'emacs-process-call-process
               program infile destination display args)))))

(defun emacs-process-start-file-process (name buffer program &rest program-args)
  "Start PROGRAM asynchronously, with file-name-handler dispatch on
`default-directory'.  This implements the local `start-file-process'
case by delegating to `emacs-process-start-process'.  Remote handlers
such as Tramp get the first chance to handle the operation (Doc 37 M4;
matches the `files.el' convention of dispatching `start-file-process' on
`default-directory' rather than on PROGRAM)."
  (let ((handler (and (boundp 'default-directory)
                      (stringp default-directory)
                      (emacs-process--find-file-name-handler
                       default-directory 'start-file-process))))
    (if handler
        (apply handler 'start-file-process name buffer program program-args)
      (apply #'emacs-process-start-process name buffer program program-args))))

;;;; --- asynchronous: start-process / make-process -------------------

(defun emacs-process-start-process (name buffer program &rest program-args)
  "Start PROGRAM in BUFFER asynchronously.  Returns the process object."
  (or (and (emacs-standalone-mode-p)
           (emacs-process--native-start-available-p)
           (ignore-errors
             (let ((process
                    (emacs-process--native-start
                     name buffer (cons program program-args) nil nil
                     (and (boundp 'process-connection-type)
                          process-connection-type)
                     nil
                     (and (fboundp 'emacs-process-coding-argument-encoder)
                          (emacs-process-coding-argument-encoder
                           nil name buffer (cons program program-args))))))
               (when (and process (fboundp 'emacs-process-coding-setup))
                 (emacs-process-coding-setup
                  process nil name buffer (cons program program-args)))
               process)))
      (condition-case nil
          (emacs-process--delegate
           'start-process
           (cons name (cons buffer (cons program program-args))))
        (emacs-process-not-implemented
         (apply #'emacs-process--fallback-make-process
                (list :name name
                      :buffer buffer
                      :command (cons program program-args)))))))

(defun emacs-process--connection-pty (type)
  "Which side of a child of `:connection-type' TYPE gets a PTY.
Return nil for none, t for both, or the side that gets a pipe instead
\(`input' or `output') when TYPE is a cons (INPUT . OUTPUT) that differs."
  (let* ((default (and (boundp 'process-connection-type)
                       process-connection-type))
         (side (lambda (part)
                 (cond ((eq part 'pty) t)
                       ((eq part 'pipe) nil)
                       (t (and default t)))))
         (in (funcall side (if (consp type) (car type) type)))
         (out (funcall side (if (consp type) (cdr type) type))))
    (cond ((and in out) t)
          (in 'output)
          (out 'input))))

(defun emacs-process-make-process (&rest plist)
  "Start a process described by PLIST (= keyword/value pairs)."
  (when (plist-member plist :coding)
    (let ((coding (plist-get plist :coding)))
      (check-coding-system (if (consp coding) (car coding) coding))
      (check-coding-system (if (consp coding) (cdr coding) coding))))
  (or (and (emacs-standalone-mode-p)
           (emacs-process--native-start-available-p)
           (ignore-errors
             (let ((process (emacs-process--native-start
              (or (plist-get plist :name) "process")
              (plist-get plist :buffer)
              (plist-get plist :command)
              (plist-get plist :filter)
              (plist-get plist :sentinel)
              (emacs-process--connection-pty
               (plist-get plist :connection-type))
              ;; GNU makes a pipe process "NAME stderr" for a stderr buffer:
              ;; `get-buffer-process' on that buffer finds it (async.el).
              (let ((stderr (plist-get plist :stderr)))
                (if (and (or (bufferp stderr) (stringp stderr))
                         (not (eq system-type 'windows-nt))
                         (fboundp 'make-pipe-process))
                    (make-pipe-process
                     :name (concat (or (plist-get plist :name) "process")
                                   " stderr")
                     :buffer stderr :noquery (plist-get plist :noquery))
                  stderr))
              (and (fboundp 'emacs-process-coding-argument-encoder)
                   (emacs-process-coding-argument-encoder
                    (plist-get plist :coding)
                    (or (plist-get plist :name) "process")
                    (plist-get plist :buffer)
                    (plist-get plist :command))))))
               (when (and process (fboundp 'emacs-process-coding-setup))
                 (emacs-process-coding-setup
                  process (plist-get plist :coding)
                  (or (plist-get plist :name) "process")
                  (plist-get plist :buffer)
                  (plist-get plist :command)))
               process)))
      (condition-case nil
          (emacs-process--delegate 'make-process plist)
        (emacs-process-not-implemented
         (apply #'emacs-process--fallback-make-process plist)))))

;;;; --- predicates / accessors ---------------------------------------

(defun emacs-process-processp (object)
  "Return non-nil if OBJECT is a process."
  (cond
   ((emacs-process--fallback-process-p object) t)
   ((emacs-process--native-process-p object) t)
   ((emacs-process--event-process-p object) t)
   ((emacs-process--network-process-p object) t)
   ((and (not (emacs-standalone-mode-p))
         ;; On a NeLisp runtime the public name is this layer's own merged
         ;; dispatcher, so delegating to it would recurse forever.
         (not (fboundp 'nelisp--repr))
         (emacs-process--delegate-p 'processp))
    (funcall (indirect-function 'processp) object))
   (t nil)))

(defun emacs-process-process-list ()
  "Return the list of currently-active processes."
  (cond
   ((and (not (emacs-standalone-mode-p))
         ;; On a NeLisp runtime the public name is this layer's own merged
         ;; dispatcher, so delegating to it would recurse forever.
         (not (fboundp 'nelisp--repr))
         (emacs-process--delegate-p 'process-list))
    (funcall (indirect-function 'process-list)))
   (t
    (let ((processes nil))
      (dolist (process (emacs-process--native-live-processes))
        ;; GNU has no process object for `call-process' without waiting.
        (unless (emacs-process--native-metadata process :unlisted)
          (push process processes)))
      (dolist (process emacs-process--fallback-processes)
        (unless (emacs-process--fallback-process-deleted-p process)
          (push process processes)))
      (dolist (process (emacs-process--event-process-list))
        (unless (memq process processes)
          (push process processes)))
      ;; A plain start owns asynchronous children and Lisp pipe channels in
      ;; the adapter registries until the editor process provider is loaded.
      (when (boundp 'nelisp-process-adapter--live)
        (dolist (process nelisp-process-adapter--live)
          (unless (memq process processes) (push process processes))))
      (when (boundp 'nelisp-process-buffer--channels)
        (dolist (process nelisp-process-buffer--channels)
          (unless (memq process processes) (push process processes))))
      (nreverse processes)))))

(defun emacs-process-process-status (process)
  "Return PROCESS's status symbol."
  (cond
   ((emacs-process--fallback-process-p process) (aref process 4))
   ((emacs-process--native-process-p process)
    ;; Publish status at dispatch boundaries. A lookup must not reap a
    ;; child halfway through a caller's filter/sentinel registration.
    (emacs-process--native-status-symbol
     process (and (fboundp 'emacs-process-posix--available-p)
                  (emacs-process-posix--available-p)
                  (emacs-process--native-metadata-cell process))))
   (t (emacs-process--delegate 'process-status (list process)))))

(defun emacs-process-process-exit-status (process)
  "Return PROCESS's exit-status integer."
  (cond
   ((emacs-process--fallback-process-p process) (or (aref process 5) 0))
   ((emacs-process--native-process-p process)
    (emacs-process--native-exit-status process))
   (t (emacs-process--delegate 'process-exit-status (list process)))))

(defun emacs-process-process-buffer (process)
  "Return PROCESS's associated buffer."
  (cond
   ((emacs-process--fallback-process-p process) (aref process 2))
   ((emacs-process--native-process-p process)
    (emacs-process--native-prop process :buffer))
   (t (emacs-process--delegate 'process-buffer (list process)))))

(defun emacs-process-process-name (process)
  "Return PROCESS's name string."
  (cond
   ((emacs-process--fallback-process-p process) (aref process 1))
   ((emacs-process--native-process-p process)
    (emacs-process--native-prop process :name))
   (t (emacs-process--delegate 'process-name (list process)))))

(defun emacs-process-process-command (process)
  "Return PROCESS's command (program + args) as a list."
  (cond
   ((emacs-process--fallback-process-p process) (aref process 3))
   ((emacs-process--native-process-p process)
    (emacs-process--native-prop process :command))
   (t (emacs-process--delegate 'process-command (list process)))))

(defalias 'emacs-process-process-live-p #'process-live-p)

(defun emacs-process-process-id (process)
  "Return PROCESS's OS pid integer (or nil if not yet running)."
  (cond
   ((emacs-process--fallback-process-p process) (aref process 9))
   ((emacs-process--native-process-p process)
    (emacs-process--native-pid process))
   (t (emacs-process--delegate 'process-id (list process)))))

(defun emacs-process-process-mark (process)
  "Return PROCESS's filter mark (used by buffer-attached output)."
  (if (emacs-process--process-object-p process)
      nil
    (emacs-process--delegate 'process-mark (list process))))

(defun emacs-process-set-process-filter (process filter)
  "Install FILTER as PROCESS's stdout/stderr callback."
  ;; process.c: a nil argument selects, and returns, the default.
  (prog1 (or filter 'internal-default-process-filter)
  (cond
   ((emacs-process--fallback-process-p process)
    (aset process 6 filter)
    filter)
   ((emacs-process--native-process-p process)
    (emacs-process--native-set-prop process :filter filter)
    ;; The core adapter reads its own plist copy when it drains output or
    ;; fires the sentinel; keep it in step so the old value is not used.
    (when (and (fboundp 'process-put) (not (emacs-process--core-owned-p process)))
      (condition-case nil (process-put process :filter filter) (error nil)))
    filter)
   (t (emacs-process--delegate 'set-process-filter (list process filter))))))

(defun emacs-process-set-process-sentinel (process sentinel)
  "Install SENTINEL as PROCESS's lifecycle callback."
  ;; process.c: a nil argument selects, and returns, the default.
  (prog1 (or sentinel 'internal-default-process-sentinel)
  (cond
   ((emacs-process--fallback-process-p process)
    (aset process 7 sentinel)
    sentinel)
   ((emacs-process--native-process-p process)
    (emacs-process--native-set-prop process :sentinel sentinel)
    ;; The core adapter reads its own plist copy when it drains output or
    ;; fires the sentinel; keep it in step so the old value is not used.
    (when (and (fboundp 'process-put) (not (emacs-process--core-owned-p process)))
      (condition-case nil (process-put process :sentinel sentinel) (error nil)))
    sentinel)
   (t (emacs-process--delegate 'set-process-sentinel
                               (list process sentinel))))))

(defun emacs-process-dispatch-pending (&optional process just-this-one adaptive-general-wait)
  "Dispatch pending process/network output and status without waiting.
Return activity for PROCESS, or any activity if nil.  Other processes are
serviced as well unless JUST-THIS-ONE requests isolated dispatch."
  (let ((any nil))
    (dolist (target (if (and process just-this-one)
                        (list process)
                      (emacs-process--native-live-processes t)))
      (when (emacs-process--native-accept (list target) adaptive-general-wait)
        (when (or (null process) (eq process target)) (setq any t))))
    (when (and (fboundp 'emacs-process-events-dispatch-pending)
               (or (not just-this-one)
                   (and (vectorp process) (> (length process) 0)
                        (eq (aref process 0) :emacs-process-events))))
      (when (emacs-process-events-dispatch-pending process just-this-one)
        (setq any t)))
    (when (fboundp 'nelisp-net-dispatch)
      (when (nelisp-net-dispatch process just-this-one)
        (setq any t)))
    (when (and (bound-and-true-p emacs-cc-pipe-process-1--channels)
               (emacs-cc-pipe-process-1--dispatch process just-this-one))
      (setq any t))
    any))

(defun emacs-process-wait-source-p (&optional process)
  "Return non-nil while PROCESS (or any process) can produce output/status."
  (let ((sources (if process (list process)
                   (append (emacs-process--native-live-processes)
                           (and (boundp 'emacs-process-events--all)
                                emacs-process-events--all)
                           (and (fboundp 'nelisp-net-live-processes)
                                (nelisp-net-live-processes)))))
        (live (and (bound-and-true-p emacs-cc-pipe-process-1--channels)
                   (seq-some (lambda (channel)
                               (or (null process) (eq process (nth 2 channel))))
                             emacs-cc-pipe-process-1--channels))))
    (dolist (target sources)
      (when (cond
             ((emacs-process--native-process-p target)
              (if (emacs-process--native-metadata-cell target)
                  (not (emacs-process--native-metadata target :sentinel-fired))
                (memq (emacs-process--native-status-symbol target) '(run stop))))
             ((emacs-process--network-process-p target)
              (nelisp-net-source-p target))
             ((and (vectorp target) (> (length target) 4)
                   (eq (aref target 0) :emacs-process-events))
              (memq (aref target 4) '(run open listen connect stop))))
        (setq live t)))
    live))

(defun emacs-process-wait-fds (seconds input-fd &optional process just-this-one)
  "Wait on live process/network fds and optional INPUT-FD for SECONDS.
Return t when an OS wait was performed, including a timeout.  A nil result
asks the shared wait to use its raw delay on hosts without this syscall ABI.
Linux x86-64 poll(2) storage is released even when interrupted or unwound."
  (when (and (or (eq system-type 'darwin)
                 (and (eq system-type 'gnu/linux)
                      (boundp 'system-configuration)
                      (string-prefix-p "x86_64" system-configuration)))
             (fboundp 'syscall-direct)
             (fboundp 'nl-ffi-memory-allocate)
             (fboundp 'nl-ffi-memory-address)
             (fboundp 'nl-ffi-memory-release))
    (let ((fds (append (and (integerp input-fd) (list input-fd))
                       (and (boundp 'emacs-cc-inotify-1-fd)
                            (>= emacs-cc-inotify-1-fd 0)
                            (list emacs-cc-inotify-1-fd))))
          (stdout nil)
          (status-poll nil))
      (dolist (target (if (and process just-this-one) (list process)
                       (emacs-process--native-live-processes)))
        ;; Keep registered child fds enrolled until dispatch observes and
        ;; fires the terminal sentinel.  Querying status here can reap the
        ;; child between dispatch and poll, hiding the now-ready pidfd.
        (when (and (emacs-process--native-process-p target)
                   (not (emacs-process--native-metadata target :sentinel-fired)))
          (let ((fd (aref target 2)))
            (when (and (integerp fd) (>= fd 0)
                       (not (eq (emacs-process--native-metadata target :filter) t))
                       (not (emacs-process--native-metadata target :stdout-eof))
                       (not (and (null process)
                                 (emacs-process--native-metadata
                                  target :adaptive-skip-this-wait))))
              (push fd fds)
              (when (emacs-process--native-metadata target :nonblocking-output)
                (push (cons fd target) stdout))))
          ;; Stderr can become ready without stdout.  It must wake the same
          ;; shared wait even when the caller deliberately discards stdout.
          (let ((fd (emacs-process--native-metadata target :stderr-fd)))
            (when (and (integerp fd) (>= fd 0)) (push fd fds)))
          (let ((fd (emacs-process--native-metadata target :pidfd)))
            (if (and (integerp fd) (>= fd 0))
                (push fd fds)
              (setq status-poll t)))
          ;; A pidfd reports exit only. Keep the existing job-control
          ;; cadence for PTYs and children with a published stop event.
          (when (or (emacs-process--native-metadata target :pty-master)
                    (emacs-process--native-metadata target :stop-signal))
            (setq status-poll t))))
      (when (and just-this-one (vectorp process) (> (length process) 2)
                 (eq (aref process 0) :emacs-process-events)
                 (integerp (aref process 2)) (>= (aref process 2) 0))
        (push (aref process 2) fds))
      (when (and (fboundp 'emacs-process-events--all-fds) (not just-this-one))
        (setq fds (append (emacs-process-events--all-fds) fds)))
      (when (fboundp 'nelisp-net-live-processes)
        (dolist (target (if (and process just-this-one)
                            (and (emacs-process--network-process-p process)
                                 (nelisp-net-source-p process)
                                 (list process))
                          (nelisp-net-live-processes)))
          ;; A connect in progress completes on writability.  An entry with
          ;; its own events is the finished pollfd word.
          (let ((events (nelisp-net-wait-events target)))
            (when (nelisp-net-pending-p target) (setq seconds 0))
            (when (nelisp-net-lookup-p target) (setq seconds (min seconds 0.01)))
            (when (/= events 0)
              (push (logior (aref target 3) (ash events 32)) fds)))))
      (when (bound-and-true-p emacs-cc-pipe-process-1--channels)
        (dolist (channel emacs-cc-pipe-process-1--channels)
          (when (and (or (not just-this-one) (null process)
                         (eq process (nth 2 channel)))
                     (not (eq (process-filter (nth 2 channel)) t)))
            (push (car channel) fds))))
      (when fds
        (let* ((count (length fds))
               (owner (nl-ffi-memory-allocate (* count 8)))
               buf
               (offset 0))
          (unwind-protect
              (progn
                (setq buf (nl-ffi-memory-address owner))
                (dolist (fd fds)
                  ;; Linux x86-64 is little-endian: fd occupies the low word,
                  ;; events=POLLIN the next short, and revents starts at bit 48.
                  (ptr-write-u64 buf offset (if (< fd #x100000000)
                                                (logior fd #x100000000)
                                              fd))
                  (setq offset (+ offset 8)))
                (let* ((interval (if status-poll (min seconds 0.05) seconds))
                       (millis (ceiling (* (max 0 (min interval 2147483)) 1000)))
                       (ready (syscall-direct 7 buf count millis 0 0 0)))
                  (when (and stdout (> ready 0))
                    (setq offset 0)
                    (dolist (fd fds)
                      (let ((process (cdr (assq fd stdout))))
                        ;; POLLHUP without POLLIN means the pipe is empty
                        ;; and its writers are gone. Keep only the exit fd.
                        (when (and process
                                   (= (logand (ash (ptr-read-u64 buf offset) -48)
                                              #x11)
                                      #x10))
                          (emacs-process--native-set-metadata process :stdout-eof t)))
                      (setq offset (+ offset 8))))))
            (nl-ffi-memory-release owner))
          t)))))

(defun emacs-process--native-accept-until (processes budget-ms)
  "Compatibility helper: service PROCESSES through the shared wait."
  (if (fboundp 'emacs-command-loop-wait)
      (cdr (emacs-command-loop-wait (/ budget-ms 1000.0) 'process
                                    (and (= (length processes) 1) (car processes))))
    (emacs-process--native-accept processes)))

(defun emacs-process-accept-process-output (&optional process seconds millisec just-this-one)
  "Wait with timer/input/process dispatch; host Emacs keeps its native wait."
  (when (and process (not (emacs-process-processp process))
             (not (processp process)))
    (signal 'wrong-type-argument (list 'processp process)))
  (unless (or (null seconds) (numberp seconds))
    (signal 'wrong-type-argument (list 'numberp seconds)))
  (unless (or (null millisec) (integerp millisec))
    (signal 'wrong-type-argument (list 'fixnump millisec)))
  (condition-case nil
      (if (and (emacs-standalone-mode-p) (fboundp 'emacs-command-loop-wait))
          (let ((budget (and (or seconds millisec)
                             (+ (or seconds 0) (/ (or millisec 0) 1000.0)))))
            (when (or budget process (emacs-process--native-live-processes)
                      (bound-and-true-p emacs-cc-thread-1--runnable)
                      (and (fboundp 'emacs-process-events--all-fds)
                           (emacs-process-events--all-fds)))
              (cdr (emacs-command-loop-wait budget 'process process just-this-one
                                            (integerp just-this-one)))))
        (if (or (and (emacs-process--native-process-p process)
                     ;; Only processes this layer started carry metadata;
                     ;; others belong to the core adapter, which must keep
                     ;; their output (its default filter inserts it).
                     (emacs-process--native-metadata-cell process))
                (and (null process)
                     emacs-process--native-process-metadata))
            (let ((got (emacs-process--native-accept-until
                        (if process
                            (list process)
                          (emacs-process--native-live-processes t))
                        (+ (* (or seconds 0) 1000) (or millisec 0))))
                  (substrate (cdr (assq 'accept-process-output
                                        emacs-process--substrate-primitives))))
              ;; Doc 213: with no PROCESS, also pump the substrate's own
              ;; processes (sockets from its `make-network-process'), which
              ;; the native loop above does not see.
              (when (and (null process) substrate)
                (when (funcall substrate nil 0) (setq got t)))
              got)
          (let ((substrate (cdr (assq 'accept-process-output
                                      emacs-process--substrate-primitives))))
            (if substrate
                (funcall substrate process seconds millisec just-this-one)
              (emacs-process--delegate 'accept-process-output
                                       (list process seconds millisec
                                             just-this-one))))))
    (emacs-process-not-implemented nil)))

(defun emacs-process-signal-process (process-or-pid signum &optional remote)
  "Send SIGNUM (number or symbol) to PROCESS-OR-PID."
  (if remote
      (emacs-process--delegate 'signal-process (list process-or-pid signum remote))
    (let ((unknown-name nil))
      (when (stringp process-or-pid)
        (let ((process (get-process process-or-pid)))
          (cond (process (setq process-or-pid process))
                ((string-match-p "\\`[0-9]+\\'" process-or-pid)
                 (setq process-or-pid (string-to-number process-or-pid)))
                (t (setq unknown-name t)))))
      (if unknown-name nil
        (if (emacs-process--fallback-process-p process-or-pid)
            (progn
              (aset process-or-pid 4 'signal)
              (aset process-or-pid 5 1)
              process-or-pid)
          (if (and (fboundp 'emacs-process-posix--available-p)
                   (emacs-process-posix--available-p)
                   (or (emacs-process--native-process-p process-or-pid)
                       (integerp process-or-pid)))
              (emacs-process-posix--signal process-or-pid signum)
            (emacs-process--delegate 'signal-process (list process-or-pid signum))))))))

(defun emacs-process-send-control-signal (process signal current-group)
  "Send a lifecycle SIGNAL without deleting PROCESS or closing its pipes."
  (if (and (emacs-process--native-process-p process)
           (fboundp 'emacs-process-posix--available-p)
           (emacs-process-posix--available-p))
      (emacs-process-posix--send process signal current-group)
    (error "Process control signaling is unavailable")))

(defun emacs-process-continue-process (process &optional current-group)
  (emacs-process-send-control-signal process 'CONT current-group)
  (unless (emacs-process--native-metadata process :control-inhibited)
    (emacs-process--native-set-metadata process :stop-signal nil)
    (emacs-process--native-invoke-sentinel process "run" 'run))
  process)

(defun emacs-process-kill-process (process)
  "Send SIGKILL to PROCESS.

Equivalent to `(signal-process PROCESS \\='KILL)'; provided as a
top-level alias for parity with the Emacs API."
  (cond
   ((emacs-process--process-object-p process)
    (emacs-process-signal-process process 'KILL))
   ((emacs-process--delegate-p 'kill-process)
    (funcall (indirect-function 'kill-process) process))
   (t
    (emacs-process-signal-process process 'KILL))))

;;;; --- I/O + lifecycle ----------------------------------------------

(defun emacs-process--native-write (process data)
  "Write DATA to the standard input of the native PROCESS, as GNU's `send_process'.
The descriptor does not block: while it takes no more, read what processes have
written, so that a child waiting for its output to be read can go on."
  (let ((fd (and (vectorp process) (> (length process) 5) (aref process 5))))
    (if (not (and (integerp fd) (>= fd 0) (memq system-type '(gnu/linux darwin))))
        (nelisp-process-write process data)
      (let* ((darwin (eq system-type 'darwin))
             ;; fcntl F_GETFL and F_SETFL with O_NONBLOCK.
             (number (if darwin #x200005c 72))
             (nonblock (if darwin 4 2048))
             (flags (syscall-direct number fd 3 0 0 0 0)))
        (when (and (>= flags 0) (= (logand flags nonblock) 0))
          (syscall-direct number fd 4 (logior flags nonblock) 0 0 0)))
      ;; `write' counts bytes.
      (when (and (multibyte-string-p data) (/= (string-bytes data) (length data)))
        (setq data (encode-coding-string data 'utf-8-emacs-unix t)))
      (let ((pos 0) (length (length data)))
        (while (< pos length)
          ;; The child may exit, or a filter close the input, while waiting.
          (unless (>= (aref process 5) 0)
            (error "Output file descriptor of %s is closed" (process-name process)))
          ;; `nelisp-process-write' signals a broken pipe itself and returns
          ;; nil for the other errors, of which a full pipe is the one to expect.
          (let ((n (nelisp-process-write
                    process (if (and (= pos 0) (<= length 65536)) data
                              (substring data pos (min length (+ pos 65536)))))))
            (if (and (integerp n) (> n 0))
                (setq pos (+ pos n))
              (unless (emacs-process--native-accept (emacs-process--native-live-processes))
                (sleep-for 0.001)))))))))

(defun emacs-process-process-send-string (process string)
  "Send STRING to PROCESS's stdin."
  (cond
   ((emacs-process--fallback-process-p process) nil)
   ((emacs-process--native-process-p process)
    ;; `send_process': a process that ended takes no input.
    ;; process.c reads the state of the process itself: the public
       ;; process-status and its arms are not asked for every send.
       (let ((status (emacs-process-process-status process)))
      (when (memq status '(exit signal closed failed))
        (error "Process %s not running: %s" (process-name process) status)))
    (when (fboundp 'nelisp-process-write)
      (let ((data (if (fboundp 'emacs-process-coding-encode-for)
                      (emacs-process-coding-encode-for process string)
                    string)))
        (if (and (eq system-type 'windows-nt)
                 (fboundp 'emacs-process-windows-send-string))
            ;; Read output while a large input is written (no pipe deadlock).
            (emacs-process-windows-send-string
             process data
             (lambda () (emacs-process--native-accept (list process))))
          (emacs-process--native-write process data))))
     (when (and (> (length string) 0)
                (eq (emacs-process--native-metadata
                     process :adaptive-read-mode) t))
       (emacs-process--native-set-metadata process :adaptive-read-delay 0)
       (emacs-process--native-adaptive-pending process nil))
    nil)
   (t
    (emacs-process--delegate 'process-send-string (list process string)))))

(defun emacs-process-process-send-eof (&optional process)
  "Send EOF to PROCESS's stdin."
  (cond
   ((emacs-process--fallback-process-p process) nil)
   ((emacs-process--native-process-p process)
    (if (and (emacs-process--native-metadata process :pty-master)
             (not (emacs-process--native-metadata process :stdin-pipe)))
        (emacs-process-process-send-string process "\004")
      (when (fboundp 'nelisp-process-close-stdin)
        (nelisp-process-close-stdin process)))
    nil)
   (t
    (emacs-process--delegate 'process-send-eof (list process)))))

(defun emacs-process--core-delete (process)
  "Delete core-owned PROCESS through the core adapter, GNU-style.
The core adapter fires the sentinel; GNU then reports a killed process as
`signal', so a process that was still running is relabelled afterwards."
  (let ((was-running (eq (emacs-process--native-status-symbol process) 'run))
        (core (cdr (assq 'delete-process emacs-process--substrate-primitives))))
    (when core (funcall core process))
    (when was-running
      (aset process 3 2)
      (aset process 4 (+ 128 9)))
    nil))

(defun emacs-process-delete-process (process)
  "Kill PROCESS."
  (if (emacs-process--fallback-process-p process)
      (progn
        (aset process 8 t)
        process)
    (if (emacs-process--native-process-p process)
        (if (emacs-process--core-owned-p process)
            (emacs-process--core-delete process)
          (emacs-process--native-delete process))
      (emacs-process--delegate 'delete-process (list process)))))

;;;; --- shell-command / shell-command-to-string ----------------------


(defvar emacs-process-shell-file-name
  (emacs-process-resolve-shell-file-name)
  "Substrate-internal mirror of `shell-file-name'.")

(defvar emacs-process-shell-command-switch "-c"
  "Substrate-internal mirror of `shell-command-switch'.")

(defun emacs-process-shell-invocation (command &optional shell)
  "Return the program and arguments that run COMMAND in a shell.
SHELL replaces the default shell on POSIX systems.  The standalone Windows
runtime has no /bin/sh, so there the user's `shell-file-name' counts."
  (if (and (eq system-type 'windows-nt) (fboundp 'nelisp--repr))
      (list shell-file-name shell-command-switch command)
    (list (or shell emacs-process-shell-file-name)
          emacs-process-shell-command-switch command)))

(defun emacs-process-shell-command (command &optional output-buffer error-buffer)
  "Execute COMMAND through the shell.

When the host's `shell-command' is available, delegate to it
unchanged.  Otherwise build a `call-process' invocation manually."
  (cond
   ((emacs-process--delegate-p 'shell-command)
    (funcall (indirect-function 'shell-command)
             command output-buffer error-buffer))
   (t
    (apply #'emacs-process-call-process
           emacs-process-shell-file-name
           nil
           (or output-buffer t)
           nil
           (list emacs-process-shell-command-switch command)))))

(defun emacs-process-shell-command-to-string (command)
  "Run COMMAND through the shell, return its stdout as a string."
  (cond
   ((and (not (emacs-standalone-mode-p))
         (emacs-process--delegate-p 'shell-command-to-string))
    (funcall (indirect-function 'shell-command-to-string) command))
   (t
    (let ((shell (emacs-process-shell-invocation command)))
      (when (fboundp 'nelisp--check-processes)
        (nelisp--check-processes (car shell)))
      (cdr (emacs-process-capture-output (car shell) (cdr shell)))))))


;;;; --- A19 follow-up: deferred filter/sentinel/plist/query/send-region ---
;; getters + plist + buffer setter + query-on-exit + send-region, mirroring
;; the existing fallback-slot / native-metadata / delegate dual pattern.

(defun emacs-process-process-filter (process)
  "Return PROCESS's stdout/stderr filter function."
  (cond
   ((emacs-process--fallback-process-p process) (aref process 6))
   ((emacs-process--native-process-p process)
    ;; GNU answers the default filter, not nil, when none was installed.
    (or (emacs-process--native-prop process :filter)
        'internal-default-process-filter))
   (t (emacs-process--delegate 'process-filter (list process)))))

(defun emacs-process-process-sentinel (process)
  "Return PROCESS's lifecycle sentinel function."
  (cond
   ((emacs-process--fallback-process-p process) (aref process 7))
   ((emacs-process--native-process-p process)
    (or (emacs-process--native-prop process :sentinel)
        'internal-default-process-sentinel))
   (t (emacs-process--delegate 'process-sentinel (list process)))))

(defun emacs-process-set-process-buffer (process buffer)
  "Set PROCESS's associated BUFFER and return BUFFER."
  (cond
   ((emacs-process--fallback-process-p process) (aset process 2 buffer) buffer)
   ((emacs-process--native-process-p process)
    (emacs-process--native-set-prop process :buffer buffer) buffer)
   (t (emacs-process--delegate 'set-process-buffer (list process buffer)))))

(defun emacs-process-process-plist (process)
  "Return PROCESS's property list."
  (cond
   ((and (fboundp 'nelisp-process-buffer-p) (nelisp-process-buffer-p process))
    (nelisp-process-buffer-user-plist process))
   ((emacs-process--process-object-p process)
    (emacs-process--native-metadata process :plist))
   ((processp process) (emacs-process--delegate 'process-plist (list process)))
   (t (signal 'wrong-type-argument (list 'processp process)))))

(defun emacs-process-set-process-plist (process plist)
  "Set PROCESS's property list to PLIST and return PLIST."
  (unless (listp plist)
    (signal 'wrong-type-argument (list 'listp plist)))
  (cond
   ((and (fboundp 'nelisp-process-buffer-p) (nelisp-process-buffer-p process))
    (nelisp-process-buffer-set-user-plist process plist))
   ((emacs-process--process-object-p process)
    (emacs-process--native-set-metadata process :plist plist)
    plist)
   ((processp process)
    (emacs-process--delegate 'set-process-plist (list process plist)))
   (t (signal 'wrong-type-argument (list 'processp process)))))

(defun emacs-process-process-query-on-exit-flag (process)
  "Return PROCESS's query-on-exit flag (default t)."
  (if (emacs-process--process-object-p process)
      (if (eq (emacs-process--native-metadata process :query-on-exit) :off) nil t)
    (emacs-process--delegate 'process-query-on-exit-flag (list process))))

(defun emacs-process-set-process-query-on-exit-flag (process flag)
  "Set PROCESS's query-on-exit FLAG and return FLAG."
  (if (emacs-process--process-object-p process)
      (progn (emacs-process--native-set-metadata
              process :query-on-exit (if flag t :off))
             flag)
    (emacs-process--delegate 'set-process-query-on-exit-flag
                             (list process flag))))

(defun emacs-process-process-send-region (process start end)
  "Send the current buffer's region START..END to PROCESS."
  (emacs-process-process-send-string
   process (buffer-substring-no-properties start end)))

(add-hook 'nelisp-process-adapter--terminal-delivery-functions
          #'emacs-process--native-adapter-terminal-delivery)

(provide 'emacs-process)

;;; emacs-process.el ends here
