;;; nelisp-process-adapter.el --- standard-name process API + ONE poll loop -*- lexical-binding: t; -*-
;;
;; Doc 184 P1-P3.  Builds directly on the native `nelisp-process-*'
;; builtins (Doc 184 S1.1, real spawn/pipe/poll/wait, not a stub) and on
;; `nelisp-async-core' (Doc 184 P0, the actor/generator-free timer
;; queue), closing the measured gaps in the prelude's own partial
;; standard-name adapter (`scripts/nelisp-stdlib-prelude.el', Doc 184
;; S1.2/S1.3):
;;
;;   - `make-process' silently dropped `:filter' -- fixed, `:filter' is
;;     stored and actually invoked as bytes arrive;
;;   - `process-filter'/`set-process-filter'/`process-sentinel'/
;;     `set-process-sentinel' did not exist -- added, over the same
;;     `process-put'/`process-get' plist the prelude already used for
;;     `:name'/`:sentinel'/`:stderr';
;;   - `accept-process-output' ignored PROCESS/SECONDS/MILLISEC/
;;     JUST-THIS-ONE and unconditionally drained + blocking-waited every
;;     pending process, then invoked the sentinel with the literal string
;;     "finished\n" no matter what really happened -- fixed: it now
;;     narrows to PROCESS (or every live process when nil), bounds the
;;     wait via `nelisp-async-core''s deadline machinery, honours
;;     JUST-THIS-ONE, and formats the real Emacs-shaped sentinel status
;;     string (finished / exited abnormally with code N / a real signal
;;     name) from the native `nelisp-process-status'/`-exit-status'.
;;
;; This is the file Doc 184 S2 calls the new, minimal "Layer B": it does
;; NOT load `packages/nelisp-process/src/nelisp-process.el' (the richer,
;; generator-blocked adapter, S1.4) -- that file is unreachable standalone
;; and is reference-only for keyword semantics.  Loading THIS file
;; instead UPGRADES the prelude's standard names in place (the same
;; upgrade-on-load pattern `nelisp-async-core.el' already uses for
;; `run-at-time'/`cancel-timer'/`sit-for' -- no `unless (fboundp ...)'
;; guards below, these definitions are meant to replace the prelude's).
;;
;; ONE event loop (Doc 184 S2/S3.3): a poll-set registry of live
;; processes, each polled with a zero-timeout `nelisp-process-poll' (the
;; native primitive is non-blocking by construction -- Doc 184 S3.3), the
;; OUTER blocking behaviour supplied by this file's own bounded
;; poll-and-sleep cycle whose sleep quantum is capped by
;; `nelisp-async-core''s next timer deadline.  Three call sites share
;; that exact loop:
;;
;;   1. `accept-process-output' (explicit, this file);
;;   2. `nelisp--repl-idle-pump' (implicit, wired into the `--repl'
;;      blank-line read step by `nl_repl_loop' in
;;      `scripts/nelisp-standalone-build.el' -- the prelude ships a
;;      default no-op version of this hook so REPL sessions that never
;;      load this file see no behaviour change; loading this file
;;      upgrades it to a real bounded pump);
;;   3. `run-at-time' with REPEAT: upgraded (via `(require
;;      'nelisp-async-core)') to the real deferred/repeating
;;      implementation, fired by both of the above -- the SAME
;;      `nelisp-async-core--fire-due' call this file's own wait loop
;;      already makes.
;;
;; A batch script (`--load'/`--eval', no `--repl') that never calls
;; `accept-process-output' and this file sees exactly today's
;; behaviour: nothing pumps in the background, matching Emacs's own
;; batch-mode contract (Doc 184 S2).
;;
;; `make-network-process' was OUT of scope under Doc 184 (S1.7/P4: no
;; native socket primitive family existed yet).  Doc 194 P0-P5 replaces
;; that stub: `feat/socket-primitives-p1' shipped the six raw-fd
;; primitives this file's `make-network-process'/`open-network-stream'
;; build on directly (P0: the synchronous CLIENT path; P4: `:nowait',
;; driven by THIS FILE's own poll loop via P3's nonblocking primitives;
;; P5: `:server t' auto-accept, same loop, same primitives), plus a
;; pure-elisp DNS resolver (`/etc/hosts' then DNS-over-TCP/53, Doc 194
;; S3.2) so a caller can pass a hostname, not only a literal IPv4/
;; `localhost'.  See docs/design/194-network-process-adapter.org for the
;; full design; this file is P0-P5's own "measured, not asserted"
;; implementation of that doc's S3.1/S3.2/S3.3.
;;
;;; Code:

(require 'nelisp-async-core)
(require 'nelisp-process-buffer)

;; Byte-level string access (Doc 161 / Doc 194 P2): NOT prelude functions,
;; native dispatch-table entries in scripts/nelisp-standalone-build.el
;; (`(:lit "string-byte")'/`(:lit "string-bytes")'), same declare-function
;; treatment as the socket primitives above.
(declare-function string-byte "ext:nelisp-runtime" (string idx))
(declare-function string-bytes "ext:nelisp-runtime" (string))

;; Native `nelisp-process-*' primitives (Doc 184 S1.1, dispatch-table
;; entries in `scripts/nelisp-standalone-build.el', not elisp defuns
;; anywhere) and the prelude's own already-shipped process helpers
;; (`scripts/nelisp-stdlib-prelude.el', not on this file's compile
;; `-L' path).  Declared so `make compile' byte-compiles this file
;; cleanly; both are real and reachable at runtime in `target/nelisp'.
(declare-function nelisp-process-start "ext:nelisp-runtime" (program &rest args))
(declare-function nelisp-process-object-p "ext:nelisp-runtime" (obj))
(declare-function nelisp-process-poll "ext:nelisp-runtime" (proc))
(declare-function nelisp-process-read-output "ext:nelisp-runtime" (proc limit &optional raw))
(declare-function nelisp-coding-utf8-tail "nelisp-coding" (bytes))
(declare-function nelisp-process-delete "ext:nelisp-runtime" (proc))
(declare-function nelisp-process-exit-status "ext:nelisp-runtime" (proc))
;; Doc 184 S1.1's stdin-write pair (`nl_bi_process_write'/`nl_bi_process_
;; close_stdin', `scripts/nelisp-standalone-build.el', dispatch-table
;; entries `(:lit "nelisp-process-write")'/`(:lit "nelisp-process-close-
;; stdin")') -- already exercised directly, unwrapped, by `make
;; standalone-reader-process-adapter-smoke''s own filter fixture
;; (Makefile).  §3.5 below is the first STANDARD-NAME (`process-send-
;; string'/`process-send-eof'/`process-send-region') caller of either.
(declare-function nelisp-process-write "ext:nelisp-runtime" (proc string))
(declare-function nelisp-process-close-stdin "ext:nelisp-runtime" (proc))
(declare-function executable-find "ext:nelisp-stdlib-prelude" (command &optional remote))
(declare-function process-get "ext:nelisp-stdlib-prelude" (process key))
(declare-function process-put "ext:nelisp-stdlib-prelude" (process key value))
(declare-function process-status "ext:nelisp-stdlib-prelude" (process))
(declare-function process-live-p "ext:nelisp-stdlib-prelude" (process))
(declare-function nelisp--syscall-read-file "ext:nelisp-runtime" (file))
;; Sockets, raw memory and calls of C functions for network processes.
(declare-function nelisp-portable-syscall "ext:nelisp-runtime" (name &rest args))
(declare-function nelisp--errno-text "ext:nelisp-stdlib-prelude" (errno))
(declare-function ptr-write-bytes "ext:nelisp-runtime" (address string))
(declare-function ptr-call "ext:nelisp-runtime" (address a1 a2 a3 a4 a5 a6))
(declare-function ptr-read-u8 "ext:nelisp-runtime" (address offset))
(declare-function ptr-read-u32 "ext:nelisp-runtime" (address offset))
(declare-function ptr-read-u64 "ext:nelisp-runtime" (address offset))
(declare-function ptr-write-u8 "ext:nelisp-runtime" (address offset value))
(declare-function ptr-write-u32 "ext:nelisp-runtime" (address offset value))
(declare-function ptr-write-u64 "ext:nelisp-runtime" (address offset value))
(declare-function ptr-read-bytes "ext:nelisp-runtime" (address count))
(declare-function nl-ffi-call "ext:nelisp-runtime" (name &rest args))
;; TLS on a network process.
(declare-function emacs-tls-ffi-continue "emacs-tls-ffi" (process))
(declare-function emacs-tls-ffi-pending "emacs-tls-ffi" (process))

;;; Poll-set registry ---------------------------------------------------

(defvar nelisp-process-adapter--live nil
  "Process objects created by this file's `make-process', not yet fully
drained + sentinel-fired.  Populated by `make-process'; pruned by
`delete-process' and by exit-detection inside the wait loop.")

(defvar nelisp-process-adapter--names (make-hash-table :test 'eq :weakness 'key)
  "Names for adapter-created processes, keyed by process identity.
Each value is a cons so a recorded nil name is distinct from no entry.")

(defun nelisp-process-adapter--name-entry (process)
  "Return the private name entry for adapter-created PROCESS, if present."
  (gethash process nelisp-process-adapter--names))

(defun nelisp-process-adapter--name (process)
  "Return adapter-created PROCESS's private name, or its core plist name."
  (let ((entry (nelisp-process-adapter--name-entry process)))
    (if entry (cdr entry) (nelisp-process-buffer-metadata-get process :name))))

(defvar nelisp-process-adapter--terminal-delivery-functions nil
  "Optional handlers that may claim terminal notification for a process.
Each function receives PROCESS and STATUS; a non-nil result means it
handled delivery and suppresses this adapter's legacy sentinel path.")

(defconst nelisp-process-adapter--poll-quantum 0.02
  "Sleep granularity (seconds) between zero-timeout `nelisp-process-poll'
passes.  `nelisp-process-poll' (Doc 184 S1.1/S3.3) is a single
non-blocking `poll(2)' call, not a wait -- the outer blocking behaviour
`accept-process-output'/`nelisp--repl-idle-pump' need comes from this
file's own bounded poll-and-sleep cycle.  Small enough that output/exit
is noticed promptly; coarse enough to cost effectively nothing at rest.")

;;; Sentinel status strings (Doc 184 S1.3/S3.2) --------------------------
;; The native exit-status encoding (`nl_bi_process_decode_status',
;; scripts/nelisp-standalone-build.el) mirrors POSIX wait-status: a
;; normal exit is the plain 0-127 code; a signal-terminated process is
;; 128+SIGNUM.  As in GNU, SIGTERM(15) reads "terminated\n" and SIGKILL(9),
;; which `delete-process' sends, reads "killed\n".

(defun nelisp-process-adapter--signal-name (code)
  "Return the lowercase Emacs-style name for signal (CODE - 128).
CODE is the native exit-status integer already known to encode a signal
termination (>= 128, per the decode convention above)."
  (let ((sig (- code 128)))
    (cond
     ((= sig 1) "hangup")
     ((= sig 2) "interrupt")
     ((= sig 3) "quit")
     ((= sig 4) "illegal instruction")
     ((= sig 6) "abort")
     ((= sig 8) "arithmetic error")
     ((= sig 9) "killed")
     ((= sig 11) "segmentation fault")
     ((= sig 13) "broken pipe")
     ((= sig 14) "alarm clock")
     ((= sig 15) "terminated")
     (t (format "signal %d" sig)))))

(defun nelisp-process-adapter--sentinel-message (proc)
  "Format PROC's real Emacs-shaped sentinel status string.
Reads the native `nelisp-process-exit-status' directly (not the
`process-exit-status' wrapper, whose `process-status' companion is not
reliable to read AFTER `delete-process' -- the native
`nl_bi_process_delete_object' always overwrites the status field to
\"deleted\" as its last step, even for a process that had already
exited normally; the exit-status field is not touched by delete and
stays the authoritative signal, per the decode convention above)."
  (let ((code (and (fboundp 'nelisp-process-exit-status)
                    (nelisp-process-exit-status proc))))
    (cond
     ((or (null code) (< code 0)) "finished\n")
     ((>= code 128) (concat (nelisp-process-adapter--signal-name code) "\n"))
     ((= code 0) "finished\n")
     (t (format "exited abnormally with code %d\n" code)))))

(defun nelisp-process-adapter--insert-default-sentinel (buffer name event)
  "Insert a default process notification into live BUFFER.
NAME and EVENT are already resolved by the owning process layer."
  (when (and buffer (buffer-live-p buffer))
    (with-current-buffer buffer
      (goto-char (point-max))
      (insert (format "\nProcess %s %s" name event)))))

(defun nelisp-process-adapter--fire-sentinel (proc status)
  "Deliver STATUS (already Emacs-shaped, see
`nelisp-process-adapter--sentinel-message') for PROC's termination.

A PROC with an explicit `:sentinel' gets exactly that: the sentinel is
called with STATUS and nothing else happens -- measured against host
Emacs 31.1, an explicit sentinel suppresses the buffer-insertion side
effect entirely (`(make-process :sentinel FN :buffer B ...)' leaves B
holding only the process's own output, never a status line).

A PROC with no `:sentinel' reproduces Emacs's own default subprocess
sentinel (`internal-default-process-sentinel'): when `:buffer' is
still live, append \"\\nProcess NAME STATUS\" at its end.  Measured
against host Emacs 31.1 (2026-09-20), byte for byte:
  exit 0                 -> \"\\nProcess e finished\\n\"
  exit 3 (nonzero)        -> \"\\nProcess e exited abnormally with code 3\\n\"
  killed by SIGKILL(9)    -> \"\\nProcess e killed\\n\"
A dead or absent `:buffer' means there is nothing to insert into, same
as a live process whose buffer was killed out from under it on a
host -- the default sentinel silently does nothing there too."
  (nelisp-process-buffer-drain-stderr proc)
  (unwind-protect
      (let ((handlers nelisp-process-adapter--terminal-delivery-functions)
            handled)
        (while (and handlers (not handled))
          (setq handled (funcall (car handlers) proc status)
                handlers (cdr handlers)))
        (unless handled
          (let ((sentinel (nelisp-process-buffer-metadata-get proc :sentinel)))
            (if sentinel
                (funcall sentinel proc status)
              (nelisp-process-adapter--insert-default-sentinel
               (nelisp-process-buffer-metadata-get proc :buffer)
               (nelisp-process-adapter--name proc)
               status)))))
    (nelisp-process-buffer-close-stderr proc)))

;;; make-process: real :filter -------------------------------------------

(defun make-process (&rest plist)
  "Doc 184 P1: standard-name `make-process', built directly on the native
`nelisp-process-*' primitives, with a real `:filter' slot the prelude's
own version (S1.2) silently dropped.

`:buffer' is stored on the same process plist as `:filter' (via
`process-put', not a separate table) -- both so a caller's `process-buffer'/
`set-process-buffer' (defined over `process-get'/`process-put' on this same
`:buffer' key, per the prelude's own `process-get'/`process-put' -- see
`nelisp-process-adapter--drain-and-fire' for the read side) sees the exact
object this function stored, and so a process with a `:buffer' but no
`:filter' gets Emacs's own default behaviour (`internal-default-process-
filter': output is appended to the buffer) instead of the output being
silently dropped -- the gap this file's own commentary above already
diagnosed for `:filter' itself, measured against host Emacs 31.1 on Linux
at 2e3361b13: `(make-process :name \"e\" :command (list \"echo\" \"hi\")
:buffer BUF)' left BUF empty here vs `\"hi\\n\"' on a host."
  (let* ((name (or (plist-get plist :name) "process"))
         (command (plist-get plist :command))
         (buffer (plist-get plist :buffer))
         (stderr-buffer (plist-get plist :stderr))
         (sentinel (plist-get plist :sentinel))
         (filter (plist-get plist :filter))
         (resolved (and command
                        (cons (or (executable-find (car command)) (car command))
                              (cdr command)))))
    (unless command (signal 'wrong-type-argument (list 'listp command)))
    (unless (fboundp 'nelisp-process-start)
      (signal 'error (list "make-process: no native process primitive (nelisp-process-start) in this runtime")))
    (let* ((transport (if (fboundp 'nl-ffi-call)
                          (nelisp-process-buffer-stderr-command resolved stderr-buffer name)
                        (list resolved nil nil)))
           (proc (condition-case err
                     (if (or (eq (plist-get plist :connection-type) 'pty)
                             (and (null (plist-get plist :connection-type))
                                  (boundp 'process-connection-type)
                                  process-connection-type
                                  (fboundp 'emacs-process-posix-spawn-pty)))
                         (if (fboundp 'emacs-process-posix-spawn-pty)
                             (emacs-process-posix-spawn-pty (car transport))
                           (error "make-process: genuine PTY provider unavailable (emacs-process-posix-spawn-pty)"))
                       (apply #'nelisp-process-start (car transport)))
                   (error
                    (when (nth 2 transport) (delete-file (nth 2 transport)))
                    (when (nth 1 transport)
                      (nelisp-process-buffer-delete (nth 1 transport)))
                    (signal (car err) (cdr err))))))
      (unless proc
        (when (nth 2 transport) (delete-file (nth 2 transport)))
        (when (nth 1 transport) (nelisp-process-buffer-delete (nth 1 transport)))
        (error "Native process start failed"))
      ;; Keep public :name properties independent from the adapter's canonical
      ;; name; process-mark may cause another layer to adopt process metadata.
      (puthash proc (cons t name) nelisp-process-adapter--names)
      (nelisp-process-buffer-metadata-put proc :sentinel sentinel)
      (nelisp-process-buffer-metadata-put proc :stderr stderr-buffer)
      (nelisp-process-buffer-metadata-put proc :filter filter)
      (let ((coding (plist-get plist :coding)))
        (nelisp-process-buffer-metadata-put proc :coding
                     (if (consp coding) coding
                       (cons (or coding 'utf-8-unix)
                             (or coding 'utf-8-unix)))))
      (nelisp-process-buffer-metadata-put proc :buffer buffer)
      (nelisp-process-buffer-metadata-put proc :stderr-channel (nth 1 transport))
      (nelisp-process-buffer-metadata-put proc :stderr-spool (nth 2 transport))
      (when (nth 1 transport) (nelisp-process-buffer-metadata-put (nth 1 transport) :owner proc))
      ;; Create the process marker eagerly; only the side effect matters.
      (when (fboundp 'nl-ffi-call) (ignore (process-mark proc)))
      (nelisp-process-buffer-metadata-put proc :adapter-sentinel-fired nil)
      (setq nelisp-process-adapter--live (cons proc nelisp-process-adapter--live))
      proc)))

(defun nelisp-make-process (&rest plist)
  (apply #'make-process plist))

;;; Filter / sentinel accessors (Doc 184 P1) ------------------------------

(when (fboundp 'nl-ffi-call)
  (defun process-filter (process)
  "Return PROCESS's filter function."
  (or (nelisp-process-buffer-metadata-get process :filter) #'internal-default-process-filter)))

(defun set-process-filter (process filter)
  "Set PROCESS's filter function to FILTER (a function of PROC and CHUNK)."
  (setq filter (if (null filter) #'internal-default-process-filter filter))
  (nelisp-process-buffer-metadata-put process :filter filter)
  filter)

(when (fboundp 'nl-ffi-call)
  (defun process-sentinel (process)
  "Return PROCESS's sentinel function."
  (or (nelisp-process-buffer-metadata-get process :sentinel) #'internal-default-process-sentinel)))

(defun set-process-sentinel (process sentinel)
  "Set PROCESS's sentinel function to SENTINEL (a function of PROC and
 the status-change STRING, Emacs's own three-shape contract -- see
 `nelisp-process-adapter--sentinel-message')."
  (setq sentinel (if (null sentinel) #'internal-default-process-sentinel sentinel))
  (nelisp-process-buffer-metadata-put process :sentinel sentinel)
  sentinel)

;;; delete-process: prune the registry, fire a real sentinel ------------

(defun delete-process (&optional process)
  "Doc 184 P2 (native subprocess) + Doc 194 P0 (`network-process'): kill/
reap PROCESS, prune it from the poll-set registry, and -- if it was
still live -- fire its sentinel with the real status string exactly
once, mirroring Emacs's own synchronous `delete-process' -> sentinel
behaviour (measured against host Emacs 30.1 in both docs: a live
process's sentinel fires with the real status string as part of the
same call, not on some later tick).  PROCESS defaults to nil (Emacs's
own \"current buffer's process\" default is not modelled -- this
runtime's buffer/process association is out of scope; nil here is
simply a no-op, not an error)."
  (cond
   ((nelisp-process-buffer-p process)
    (nelisp-process-buffer-delete process))
   ((and process (nelisp--network-process-p process))
    (nelisp-net--delete process))
   ((and process (fboundp 'nelisp-process-object-p) (nelisp-process-object-p process))
    (let ((was-running (eq (and (fboundp 'process-status) (process-status process)) 'run))
          (already-fired (nelisp-process-buffer-metadata-get process :adapter-sentinel-fired)))
      ;; GNU delete-process kills a live child synchronously.  The raw
      ;; runtime deletion alone asks for termination (SIGTERM).
      (when (and was-running (memq system-type '(gnu/linux darwin))
                 (fboundp 'signal-process))
        (signal-process process 'KILL))
      (when (fboundp 'nelisp-process-delete) (nelisp-process-delete process))
      (setq nelisp-process-adapter--live (delq process nelisp-process-adapter--live))
      (when (and was-running (not already-fired))
        (nelisp-process-buffer-metadata-put process :adapter-sentinel-fired t)
        (nelisp-process-adapter--fire-sentinel
         process (nelisp-process-adapter--sentinel-message process))))))
  nil)

(defun kill-process (&optional process _current-group)
  (delete-process process))

;;; The ONE poll loop (Doc 184 S2/S3.3) -----------------------------------

(defun nelisp-process-adapter--insert-output (proc chunk)
  "Insert CHUNK into PROC's `:buffer', mirroring host Emacs's default
process filter (`internal-default-process-filter') for a process that
has a `:buffer' but no `:filter': the reproducer this closes is
`(make-process :buffer BUF ...)' with no `:filter' at all, whose
output this file used to drop on the floor entirely (measured against
host Emacs 31.1 on Linux at 2e3361b13: BUF stayed empty here, held
\"hi\\n\" on a host).

The marker is Lisp-owned and follows buffer edits. Point moves with output
only when it was at that marker before insertion."
  (if (fboundp 'nl-ffi-call)
      (nelisp-process-buffer-insert proc chunk)
    (let ((buffer (nelisp-process-buffer-metadata-get proc :buffer)))
      (when (and buffer (buffer-live-p buffer))
        (with-current-buffer buffer
          (let ((moving (= (point) (point-max))))
            (save-excursion (goto-char (point-max)) (insert chunk))
            (when moving (goto-char (point-max)))))))))

(defun nelisp-process-adapter--dispatch-output (proc chunk filter)
  "Deliver CHUNK read from PROC: call FILTER when non-nil -- exactly as
before this fix, a process with a real `:filter' installed still gets
ONLY the filter call, nothing is inserted into `:buffer' (matching
Emacs: installing a filter takes over the buffer-insertion job too).
With no FILTER, fall back to `nelisp-process-adapter--insert-output'
instead of silently discarding CHUNK."
  (if filter
      (funcall filter proc chunk)
    (nelisp-process-adapter--insert-output proc chunk)))

(defun nelisp-process-adapter--decode-output (proc bytes filter &optional last)
  "Decode raw subprocess BYTES, retaining incomplete UTF-8 between reads."
  (let ((coding (car (nelisp-process-buffer-metadata-get proc :coding))))
    (if (memq coding '(binary no-conversion raw-text raw-text-unix))
        (when (> (length bytes) 0)
          (setq last-coding-system-used coding)
          (nelisp-process-adapter--dispatch-output proc bytes filter))
      (let ((pending (nelisp-process-buffer-metadata-get proc :coding-tail)))
        (when pending (setq bytes (concat pending bytes)))
        ;; An ASCII byte at the end leaves nothing open.  In a plain start
        ;; this also saves loading nelisp-coding (0.11 s) for such output.
        (let ((tail (cond
                     ((or last (= (length bytes) 0)
                          (< (aref bytes (1- (length bytes))) 128))
                      0)
                     (t (unless (fboundp 'nelisp-coding-utf8-tail)
                          (require 'nelisp-coding))
                        (nelisp-coding-utf8-tail bytes)))))
          (nelisp-process-buffer-metadata-put proc :coding-tail (and (> tail 0) (substring bytes (- tail))))
          (when (> tail 0) (setq bytes (substring bytes 0 (- tail))))
          (when (> (length bytes) 0)
            (setq last-coding-system-used (or coding 'utf-8-unix))
            (nelisp-process-adapter--dispatch-output
             proc (decode-coding-string bytes (or coding 'utf-8-unix)) filter)))))))

(defun nelisp-process-adapter--drain-and-fire (proc)
  "One zero-timeout poll pass over PROC: dispatch any new output to its
filter, and -- on first-observed exit -- fire its sentinel with the
real status string and prune PROC from the live registry.
Returns non-nil iff real output BYTES were delivered (matching Emacs's
own `accept-process-output' contract, measured against host Emacs
30.1: a status-only change with no output produces a nil return; only
actual bytes produce t).

Doc 194 P0-P3: `make-network-process' adds its `network-process' objects
to this SAME shared `nelisp-process-adapter--live' registry (Doc 194
S3.1's own design).  A `network-process' is dispatched to
`nelisp-process-adapter--drain-and-fire-network' (P4/P5's own real
nonblocking wiring, S3.3) instead of the native `nelisp-process-poll'
path below, which assumes the OTHER tagged-vector shape (a fixed-offset
native process object) and does not know this one."
  (if (nelisp-process-buffer-p proc)
      (nelisp-process-buffer-drain proc)
  (if (nelisp--network-process-p proc)
      (nelisp-net--service proc)
    (let* ((ev (nelisp-process-poll proc))
           (ready (aref ev 0))
           (exited (aref ev 1))
           (got-bytes (nelisp-process-buffer-drain-stderr proc))
           (filter (nelisp-process-buffer-metadata-get proc :filter)))
      (when (= ready 1)
        (let ((chunk (nelisp-process-read-output proc 65536 t)))
          (when (and chunk (> (length chunk) 0))
            (setq got-bytes t)
            (nelisp-process-adapter--decode-output proc chunk filter))))
      (when (and (= exited 1) (not (nelisp-process-buffer-metadata-get proc :adapter-sentinel-fired)))
        ;; A process can exit with a final chunk still sitting in the pipe;
        ;; drain once more before declaring it done.
        (let ((chunk (nelisp-process-read-output proc 65536 t)))
          (when (and chunk (> (length chunk) 0))
            (setq got-bytes t)
            (nelisp-process-adapter--decode-output proc chunk filter)))
        (nelisp-process-adapter--decode-output proc (unibyte-string) filter t)
        (nelisp-process-buffer-metadata-put proc :adapter-sentinel-fired t)
        (setq nelisp-process-adapter--live (delq proc nelisp-process-adapter--live))
        (nelisp-process-adapter--fire-sentinel
         proc (nelisp-process-adapter--sentinel-message proc)))
      got-bytes))))

(defun nelisp-process-adapter--pump-once (targets stop-after-first &optional wanted)
  "One non-blocking pass over TARGETS.  Returns non-nil iff any target
delivered real output bytes; with WANTED, iff WANTED did.  When
STOP-AFTER-FIRST is non-nil, stops polling the remaining targets as soon
as that has happened (Doc 184 S1.3's measured defect: the old
`accept-process-output' drained *every* pending process unconditionally;
this is the fix)."
  (let ((any nil))
    (catch 'nelisp-process-adapter--pump-done
      (dolist (p targets)
        (when (and (nelisp-process-adapter--drain-and-fire p)
                   (or (null wanted) (eq p wanted)))
          (setq any t)
          (when stop-after-first (throw 'nelisp-process-adapter--pump-done nil)))))
    any))

(defun nelisp-process-adapter--targets (process just-this-one)
  "Return the processes a wait for PROCESS services.
Network connections are served whatever PROCESS is waited for (a server
and its client live in the same process), in descriptor order like
GNU's wait loop.  JUST-THIS-ONE restricts the wait to PROCESS."
  (if (and process just-this-one)
      (list process)
    (let ((network nil) (other nil))
      (dolist (p nelisp-process-adapter--live)
        (if (nelisp--network-process-p p)
            (setq network (cons p network))
          (setq other (cons p other))))
      (setq network (sort network (lambda (a b) (< (aref a 3) (aref b 3)))))
      (cond
       ((null process) (append network (nreverse other)))
       ((nelisp--network-process-p process)
        (if (memq process network) network (cons process network)))
       (t (cons process network))))))

(defconst nelisp-process-adapter--idle-quantum-max 0.1
  "Longest sleep (seconds) between polls once nothing has arrived for a
while.  Doc 213: every poll pass runs interpreted Lisp, so a fixed 20 ms
quantum alone cost ~0.18 of a core on an idle Windows daemon (measured
2026-10-10, after `nl_os_nanosleep' started sleeping at all).  The
quantum doubles per empty pass up to this cap and drops back to
`nelisp-process-adapter--poll-quantum' as soon as output arrives, so a
busy exchange keeps its 20 ms latency and an idle loop wakes ~10 times
a second.")

(defvar nelisp-process-adapter--idle-passes 0
  "Consecutive poll passes without output, across wait calls.
Kept global so a caller that waits in short slices (a daemon calling
`accept-process-output' with 0.5 s in a loop) still backs off.")

(defun nelisp-process-adapter--quantum (targets)
  "Return this pass's poll quantum for TARGETS.
With nothing to poll, only timers and the caller's deadline can end
the wait, so the quantum does not bound the sleep at all."
  (if (null targets)
      3600.0
    (min nelisp-process-adapter--idle-quantum-max
         (* nelisp-process-adapter--poll-quantum
            (expt 2 (min nelisp-process-adapter--idle-passes 4))))))

(defun nelisp-process-adapter--sleep-gap (next-timer-deadline wait-deadline
                                                              &optional targets)
  "Bound this pass's sleep by the poll quantum for TARGETS, the next timer
deadline, and the caller's own wait deadline -- whichever is soonest."
  (let ((now (nelisp-async-core--now))
        (gap (nelisp-process-adapter--quantum targets)))
    (when next-timer-deadline (setq gap (min gap (max 0.0 (- next-timer-deadline now)))))
    (when wait-deadline (setq gap (min gap (max 0.0 (- wait-deadline now)))))
    (max gap 0.0)))

(defun nelisp-process-adapter--wait (process wait-seconds millisec just-this-one)
  "The shared wait loop behind `accept-process-output'/
`nelisp--repl-idle-pump' (Doc 184 S2/S3.3).  PROCESS narrows polling to
one process; nil polls every live process.  SECONDS/MILLISEC bound the
wait (both nil = wait indefinitely, matching Emacs).  JUST-THIS-ONE, if
an integer, also suspends firing due timers during the wait (Emacs's
own documented JUST-THIS-ONE nuance); any other non-nil value still
narrows polling to the first ready target (already this loop's default
behaviour -- Doc 184 S1.3's fix).  Returns non-nil iff real output was
received before the deadline."
  (let* ((skip-timers (integerp just-this-one))
         ;; nil TARGETS (no PROCESS given, nothing registered) is legal and
         ;; common -- e.g. a caller waiting purely for a timer to fire
         ;; (Doc 184's own "run-at-time REPEAT through the SAME loop"
         ;; claim: this wait loop still fires due timers with an empty
         ;; poll set).  Only a non-nil PROCESS ever makes TARGETS non-nil.
         (targets nil)
         (have-timeout (or (numberp wait-seconds) (numberp millisec)))
         (timeout-secs (and have-timeout
                            (+ (if (numberp wait-seconds) wait-seconds 0)
                               (/ (if (numberp millisec) millisec 0) 1000.0))))
         (deadline (and timeout-secs (+ (nelisp-async-core--now) timeout-secs)))
         (got nil))
    (unless skip-timers (nelisp-async-core--fire-due (nelisp-async-core--now)))
    (catch 'nelisp-process-adapter--wait-done
      (while t
        (setq targets (nelisp-process-adapter--targets process just-this-one))
        (when (nelisp-process-adapter--pump-once targets t process)
          (setq got t)
          (setq nelisp-process-adapter--idle-passes 0)
          (throw 'nelisp-process-adapter--wait-done nil))
        (setq nelisp-process-adapter--idle-passes
              (1+ nelisp-process-adapter--idle-passes))
        (when (and deadline (>= (nelisp-async-core--now) deadline))
          (throw 'nelisp-process-adapter--wait-done nil))
        (when (and process
                   (if (nelisp--network-process-p process)
                       (not (nelisp-net-source-p process))
                     (and (not (eq (and (fboundp 'process-status)
                                        (process-status process))
                                   'run))
                          (nelisp-process-buffer-metadata-get process :adapter-sentinel-fired))))
          ;; PROCESS is dead and fully drained -- nothing more will
          ;; ever arrive, so stop instead of spinning to the deadline.
          (throw 'nelisp-process-adapter--wait-done nil))
        (unless skip-timers (nelisp-async-core--fire-due (nelisp-async-core--now)))
        (let ((nd (and (not skip-timers) (nelisp-async-core--next-deadline))))
          (when (and (null deadline) (null targets) (null nd))
            ;; Nothing to poll, no timer armed, no timeout given: waiting
            ;; longer can never produce anything.  Stop instead of hanging
            ;; forever.
            (throw 'nelisp-process-adapter--wait-done nil))
          (nelisp-async-core--nanosleep
           (nelisp-process-adapter--sleep-gap nd deadline targets)))))
    got))

(defun accept-process-output (&optional process wait-seconds millisec just-this-one)
  "Doc 184 P2: standard-name `accept-process-output' that actually reads
PROCESS/SECONDS/MILLISEC/JUST-THIS-ONE, closing S1.3's measured defect
(the prelude's own version read none of them, via `&rest _args', and
unconditionally blocking-waited + drained every pending process)."
  (nelisp-process-adapter--wait process wait-seconds millisec just-this-one))

;;; REPL idle pump (Doc 184 P3) --------------------------------------------
;; Wired into `--repl''s blank-line read step by `nl_repl_loop'
;; (scripts/nelisp-standalone-build.el).  The prelude ships a default
;; no-op version of this hook (`scripts/nelisp-stdlib-prelude.el') so a
;; REPL session that never loads this file sees no behaviour change --
;; matching Emacs's own batch-mode contract of not pumping outside an
;; explicit wait.  Loading this file upgrades the hook to a real bounded
;; pump, sharing the exact same wait loop `accept-process-output' uses.

(defun nelisp--repl-idle-pump ()
  "Fire due timers and poll every live process once, bounded to a small
fixed window, so a timer armed from the REPL or output from a
backgrounded process becomes visible between prompts without the user
calling `accept-process-output'/`sit-for' by hand."
  (nelisp-process-adapter--wait nil 0 50 nil)
  nil)

;;; Host resolution (Doc 194 S3.2) -----------------------------------------
;; Phase A (feat/socket-primitives-p1, unchanged): literal `localhost' and
;; IPv4 dotted-decimal, handled entirely inside `nelisp-socket-connect'/
;; -listen's own native `nl_socket_build_sockaddr'.  Phases B/C below run
;; BEFORE those primitives are ever called, so by the time a host string
;; reaches them it is always already Phase-A-shaped -- no native change,
;; no chicken-and-egg (the DNS resolver itself, Phase C, is addressed by
;; a numeric IPv4 literal, which Phase A already reaches directly).

(defun nelisp--ipv4-dotted-p (host)
  "Return non-nil if HOST is a plausible 4-octet dotted-decimal IPv4
literal.  Mirrors `nl_socket_build_sockaddr''s own native
`nl_ipv4_parse_dotted' accept grammar (Doc 194 S1.1) closely enough to
decide whether host RESOLUTION (Phase B/C below) is needed at all --
exact per-octet range/leading-zero validation is left to that native
parser, which still runs, unchanged, after this decision either way."
  (and (stringp host)
       (let ((parts (split-string host "\\." t)))
         (and (= (length parts) 4)
              (not (memq nil (mapcar (lambda (p) (string-match-p "\\`[0-9]+\\'" p)) parts)))))))

(defun nelisp--net-host-string (host &optional family)
  "Normalize the `:host' plist value HOST the way real Emacs's own
`make-network-process' does before resolution (measured Doc 194 S1.3):
nil or the symbol `local' both mean the loopback interface.  Anything
else must already be a string; the ACTUAL resolution -- literal passthrough,
`/etc/hosts', or DNS -- happens one level up, in `nelisp--resolve-host'.

FAMILY (Doc 194 IPv6 phase, P7) is an optional new argument: when
`\\='ipv6', the nil/`local' loopback default becomes \"::1\" instead of
\"127.0.0.1\".  Every call site before this phase omits FAMILY, so this
addition changes nothing for them -- `(nelisp--net-host-string host)'
with no second argument behaves exactly as it always has."
  (cond
   ((or (null host) (eq host 'local)) (if (eq family 'ipv6) "::1" "127.0.0.1"))
   ((stringp host) host)
   (t (signal 'wrong-type-argument (list 'stringp host)))))

;;; IPv6 literal parsing, pure elisp (Doc 194 IPv6 phase (P7), SCOPE item 3)
;;; -------------------------------------------------------------------------
;; Independent of, and NOT shared with, the native `nl_ipv6_*' family in
;; `scripts/nelisp-standalone-build.el' -- that native layer builds the
;; 28-byte `sockaddr_in6' struct directly from a raw host STRING passed to
;; `nelisp-socket-listen'/-connect (mirroring how `nl_socket_build_
;; sockaddr' already handles IPv4 literals natively, unchanged).  THIS
;; layer exists for everything that needs to REASON about an IPv6 address
;; at the elisp level without a socket call: `:family' auto-detection
;; below, the dual-stack DNS decision (Phase C, further down), and
;; formatting a raw AAAA answer's 16 RDATA bytes back into a literal
;; string.  Two independent implementations of the same RFC 4291 sec 2.2
;; grammar is a real cost, but the raw socket primitives (native, no
;; elisp involved at the call site at all) and this elisp reasoning layer
;; are separate SCOPE items by design (see this doc's own P7 section) --
;; matching how Phase 1's IPv4 dotted-quad grammar ALSO already has two
;; independent checkers, `nl_ipv4_parse_dotted' (native, authoritative
;; for what a raw primitive call accepts) and `nelisp--ipv4-dotted-p'
;; (elisp, above, "close enough to decide whether resolution is needed at
;; all").

(defun nelisp--ipv6-literal-p (text)
  "Return non-nil if TEXT (already bracket-stripped) looks like an IPv6
literal -- contains a colon.  Mirrors the native `nl_ipv6_has_colon_walk'
family-detection convention (Doc 194 IPv6 phase S1.1): neither
\"localhost\" nor an IPv4 dotted-decimal literal ever contains one, so
this check can never mis-route Phase 1's own two literal forms."
  (and (stringp text) (string-match-p ":" text)))

(defun nelisp--ipv6-strip-brackets (host)
  "Strip one bracket pair (\"[::1]\" -> \"::1\"), the `open-network-
stream'/URL display form (Doc 194 IPv6 phase SCOPE item 3).  HOST
without brackets passes through unchanged."
  (if (and (stringp host) (> (length host) 1)
           (string-prefix-p "[" host) (string-suffix-p "]" host))
      (substring host 1 -1)
    host))

(defun nelisp--ipv6-take (n list)
  "First N elements of LIST, or all of LIST if shorter.  A small local
helper rather than `seq-take' -- this file is embedded as executable
prelude source into the default standalone binary (`tools/nelisp-
binary-size-baseline.txt''s own accounting), which does not load
`seq.el'."
  (if (or (<= n 0) (null list))
      nil
    (cons (car list) (nelisp--ipv6-take (1- n) (cdr list)))))

(defun nelisp--ipv6-group-value (text)
  "Parse TEXT as 1-4 hex digits -> an integer 0-65535, or nil if TEXT is
not exactly that shape (empty, too long, or a non-hex character)."
  (and (stringp text)
       (> (length text) 0)
       (<= (length text) 4)
       (string-match-p "\\`[0-9a-fA-F]+\\'" text)
       (string-to-number text 16)))

(defun nelisp--ipv6-find-dcolon-pos (text)
  "Return the character index of the FIRST \"::\" run in TEXT, or nil.
A SECOND \"::\" later in TEXT is deliberately not special-cased here --
it lands inside `nelisp--ipv6-parse-segment''s own `split-string' walk
over whichever half it falls in, which rejects it via an empty group
between two adjacent colons (mirrors the native `nl_ipv6_find_dcolon''s
own first-occurrence-only convention, S1.1 above)."
  (string-match "::" text))

(defun nelisp--ipv6-parse-segment (text)
  "Parse TEXT -- one side of a \"::\" split, or the whole literal body
when there is no \"::\" -- into a list of 16-bit GROUP integers.  An
embedded dotted-IPv4 tail (RFC 4291 sec 2.2, \"::ffff:1.2.3.4\") is only
valid as the LAST colon-separated part and expands to its own two
groups, reusing `nelisp--ipv4-dotted-p' (Phase A, above) for its own
validation.  Returns nil for an EMPTY TEXT (the compressed side of a
leading/trailing \"::\", or a genuinely empty literal) -- the CALLER
distinguishes \"empty, valid\" (a `::' compression side) from
\"malformed\" using TEXT itself, not this return value alone.  Signals
`nelisp-dns-error' on anything that is not a valid group list -- an
out-of-range hex value cannot occur (`nelisp--ipv6-group-value' already
bounds a 1-4 hex digit group to 0-65535, always representable), but a
malformed group (non-hex, too long, or an empty group from an adjacent
`::' this TEXT should never itself contain once the caller has already
removed the real `::') is exactly what this rejects."
  (if (zerop (length text))
      nil
    (let ((parts (split-string text ":"))
          (groups nil))
      (while parts
        (let ((part (car parts)))
          (cond
           ((and (null (cdr parts)) (string-match-p "\\." part))
            (unless (nelisp--ipv4-dotted-p part)
              (signal 'nelisp-dns-error
                      (list "malformed IPv6 literal (bad embedded IPv4 tail)" part)))
            (let ((octets (mapcar #'string-to-number (split-string part "\\."))))
              (when (memq nil (mapcar (lambda (o) (and (>= o 0) (<= o 255))) octets))
                (signal 'nelisp-dns-error
                        (list "malformed IPv6 literal (IPv4 tail octet out of range)" part)))
              (setq groups (append groups
                                    (list (+ (* (nth 0 octets) 256) (nth 1 octets))
                                          (+ (* (nth 2 octets) 256) (nth 3 octets)))))))
           (t
            (let ((v (nelisp--ipv6-group-value part)))
              (unless v
                (signal 'nelisp-dns-error (list "malformed IPv6 literal (bad group)" part)))
              (setq groups (append groups (list v)))))))
        (setq parts (cdr parts)))
      groups)))

(defun nelisp--ipv6-parse-groups (text)
  "Parse TEXT -- a complete RFC 4291 sec 2.2 IPv6 address body, no
brackets -- into a list of exactly 8 16-bit GROUP integers, applying
`::' zero-compression (at any position, including a bare \"::\") when
present.  Signals `nelisp-dns-error' on anything malformed: wrong group
count with no compression, too many groups even WITH compression, or
anything `nelisp--ipv6-parse-segment' itself already rejects."
  (let ((dc (nelisp--ipv6-find-dcolon-pos text)))
    (if (null dc)
        (let ((groups (nelisp--ipv6-parse-segment text)))
          (unless (= (length groups) 8)
            (signal 'nelisp-dns-error
                    (list "malformed IPv6 literal (wrong group count, no `::')" text)))
          groups)
      (let* ((left (substring text 0 dc))
             (right (substring text (+ dc 2)))
             (left-groups (nelisp--ipv6-parse-segment left))
             (right-groups (nelisp--ipv6-parse-segment right))
             (total (+ (length left-groups) (length right-groups))))
        (when (> total 8)
          (signal 'nelisp-dns-error
                  (list "malformed IPv6 literal (too many groups with `::')" text)))
        (append left-groups (make-list (- 8 total) 0) right-groups)))))

(defun nelisp--ipv6-parse (host)
  "Parse HOST (optionally bracketed, e.g. \"[::1]\") as an RFC 4291 sec
2.2 IPv6 literal, returning a list of 8 16-bit GROUP integers.  Signals
`nelisp-dns-error' if HOST is not a valid literal.  The full form, `::'
zero-compression at any position, an embedded dotted-IPv4 tail, and the
bracket form all parse (Doc 194 IPv6 phase, SCOPE item 3).  The exact
inverse of `nelisp--ipv6-unparse'; `test/nelisp-process-adapter-test.el'
composes the two and checks the GROUPS come back unchanged for a
reference table of literals (\"::\", \"::1\", a full form, \"::ffff:v4\",
and the bracketed form)."
  (nelisp--ipv6-parse-groups (nelisp--ipv6-strip-brackets host)))

(defun nelisp--ipv6-unparse (groups)
  "Format an 8-element GROUPS list (16-bit integers, `nelisp--ipv6-parse's
own return shape) as a canonical `::'-compressed IPv6 literal string
(RFC 5952: compress the LONGEST run of two-or-more consecutive zero
groups; lowercase hex, no leading zeros).  The exact inverse of
`nelisp--ipv6-parse' -- see that function's own docstring for the
round-trip test."
  (let ((best-start nil) (best-len 0) (run-start nil) (run-len 0) (i 0))
    (dolist (g groups)
      (if (= g 0)
          (progn
            (when (null run-start) (setq run-start i))
            (setq run-len (1+ run-len))
            (when (> run-len best-len) (setq best-len run-len best-start run-start)))
        (setq run-start nil run-len 0))
      (setq i (1+ i)))
    (if (and best-start (>= best-len 2))
        (concat (mapconcat (lambda (g) (format "%x" g))
                            (nelisp--ipv6-take best-start groups) ":")
                "::"
                (mapconcat (lambda (g) (format "%x" g))
                           (nthcdr (+ best-start best-len) groups) ":"))
      (mapconcat (lambda (g) (format "%x" g)) groups ":"))))

(defun nelisp--ipv6-bytes-to-groups (bytes)
  "BYTES a list of 16 raw integers (a DNS AAAA answer's RDATA, Doc 194
IPv6 phase) -> a list of 8 16-bit GROUP integers, the shared
representation `nelisp--ipv6-unparse'/`nelisp--ipv6-parse' both use."
  (let (groups (rest bytes))
    (while rest
      (push (+ (* (car rest) 256) (cadr rest)) groups)
      (setq rest (cddr rest)))
    (nreverse groups)))

(defun nelisp--ipv6-groups-to-bytes-string (groups)
  "The inverse of `nelisp--ipv6-bytes-to-groups': an 8-element GROUPS
list -> a 16-byte raw STRING.  `unibyte-string', NOT `string' -- measured
against this exact case on `target/nelisp' (not assumed, and not the
same conclusion `nelisp--dns-u16-be' above reached for ITS OWN narrower
value range): `(string 13 184)' -- 184 >= 128, a value THIS function
routinely needs to represent (any IPv6 group byte) but `nelisp--dns-u16-
be''s own callers never do (every one of THEIR values is < 128 by
construction, that function's own docstring) -- comes back as THREE
bytes (13 194 184) through `string-bytes'/`string-byte', not two:
`string' UTF-8-encodes an integer argument >= 128 as a multi-byte
CODEPOINT (exactly like it correctly does for `aref'/`length' access,
which is real Emacs's own ordinary multibyte-string behavior), it does
NOT store it as one raw byte the way `nl_alloc_str' (received socket
bytes) does.  `(unibyte-string 13 184)' measured, on the same binary, to
answer the intended two bytes (13 184) through `string-bytes'/`string-
byte', and to compose correctly under `concat' with itself and with
plain `string' fragments (measured together, not assumed).  So
`nelisp--dns-u16-be''s own docstring claim that plain `string' \"round-
trips the full 0-255 range correctly\" holds only for the narrow set of
values every EXISTING P2 call site restricts itself to (ID capped below
128*256, QTYPE/QCLASS/count fields all small enums) -- not in general;
this function is the first in this file to actually need the >= 128
half of that range, and using `unibyte-string' here is this phase's own
fix for it, out of scope to touch anything upstream of this new
function."
  (apply #'concat
         (mapcar (lambda (g) (unibyte-string (logand (ash g -8) 255) (logand g 255))) groups)))

;; Phase B -- /etc/hosts, pure elisp, zero native change (Doc 194 S3.2).

(defvar nelisp--etc-hosts-file "/etc/hosts"
  "Path consulted by `nelisp--hosts-file-lookup' (Doc 194 P1).  A test can
let-bind this to a fixture file without touching the real system table.")

(defun nelisp--hosts-file-parse-line (line)
  "Return (HOSTNAME . IP) conses for each hostname/alias on LINE, or nil.
LINE is one physical /etc/hosts line: an address followed by one or more
whitespace-separated hostnames; `#' starts a trailing comment (POSIX
hosts(5)).  IPv6 lines parse the same way -- this phase's own IPv4-only
`nl_socket_build_sockaddr' (Doc 194 S1.1) just never matches their
address string later, so a mixed A/AAAA pair for one name still lets the
usable A entry through."
  (let* ((no-comment (car (split-string line "#")))
         (fields (split-string no-comment nil t)))
    (when (>= (length fields) 2)
      (let ((ip (car fields)))
        (mapcar (lambda (h) (cons h ip)) (cdr fields))))))

(defun nelisp--hosts-file-table (&optional file)
  "Parse FILE (default `nelisp--etc-hosts-file') into an alist of
\(HOSTNAME . \"A.B.C.D\"), first matching line wins per hostname --
matching POSIX/glibc `files' lookup order."
  (let ((path (or file nelisp--etc-hosts-file))
        (table nil))
    (when (file-exists-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (dolist (line (split-string (buffer-string) "\n"))
          (dolist (pair (nelisp--hosts-file-parse-line line))
            (unless (assoc (car pair) table) (push pair table))))))
    (nreverse table)))

(defun nelisp--hosts-file-lookup (name &optional file)
  "Return NAME's IPv4 address string from `/etc/hosts' (or FILE), or nil
if NAME is not listed there (Doc 194 P1)."
  (cdr (assoc name (nelisp--hosts-file-table file))))

(defun nelisp--hosts-file-lookup-typed (name qtype &optional file)
  "Doc 194 IPv6 phase: like `nelisp--hosts-file-lookup' but restricted to
QTYPE's address family -- `a' (IPv4, an address string with no ':') or
`aaaa' (IPv6, one WITH a ':').  A SEPARATE scan, not built on
`nelisp--hosts-file-table' (which keeps only the FIRST line per NAME
regardless of family, Doc 194 P1's own untyped convention, unchanged) --
this one scans every line for NAME so a file listing e.g. both a
\"::1 localhost\" AND a \"127.0.0.1 localhost\" line resolves correctly
for EITHER family regardless of which line comes first, letting `\\='aaaa'
resolution reach an IPv6 entry even when an earlier IPv4 line for the
same NAME would otherwise shadow it under the untyped lookup's
first-line-wins rule."
  (let ((path (or file nelisp--etc-hosts-file)))
    (when (file-exists-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (catch 'nelisp--hosts-file-typed-found
          (dolist (line (split-string (buffer-string) "\n"))
            (dolist (pair (nelisp--hosts-file-parse-line line))
              (when (and (equal (car pair) name)
                         (eq (if (nelisp--ipv6-literal-p (cdr pair)) 'aaaa 'a) qtype))
                (throw 'nelisp--hosts-file-typed-found (cdr pair)))))
          nil)))))

;; Phase C -- DNS-over-TCP/53, pure elisp on Phase 1's own primitives
;; (Doc 194 P2/S3.2).  RFC 7766 (mandatory-to-implement in every
;; conformant resolver): a 2-byte big-endian length prefix followed by
;; the identical wire-format message UDP DNS uses (RFC 1035 S4).  Chosen
;; over UDP specifically because `nl_socket_listen_impl'/`nl_socket_
;; connect_impl' hardcode `SOCK_STREAM' at socket-creation time (Doc 194
;; S1.1) -- TCP needs zero native changes; UDP would need a new
;; socket-type parameter (Doc 194 S6, not built here).

(define-error 'nelisp-dns-error "NeLisp DNS resolution error")
;; The socket primitives signal this bare symbol (no error-conditions), so a
;; plain `(error ...)' handler never matched it and a refused connect leaked
;; instead of becoming the GNU-shaped `file-error' (see
;; `nelisp--network-process-signal-refused').
(define-error 'nelisp-socket-error "NeLisp socket error")

(defvar nelisp-dns-resolver-ip nil
  "Numeric IPv4 address of the DNS-over-TCP/53 resolver
`nelisp--dns-resolve-a' connects to.  nil (the default) means \"read
`/etc/resolv.conf''s first `nameserver' line, falling back to
1.1.1.1\" -- see `nelisp--dns-resolver-ip'.  Set this directly to skip
both and pin a specific resolver (e.g. a loopback DNS-over-TCP test
stub).")

(defvar nelisp-dns-resolver-port 53)

(defun nelisp--resolv-conf-nameserver (&optional file)
  "First `nameserver' line's address in /etc/resolv.conf (or FILE), or
nil if the file does not exist or has no such line.  Plain line-split +
`split-string' rather than buffer-based `re-search-forward' (not
available in this runtime's prelude, Doc 143's own regex layer covers
`string-match'/-p only) -- the same style already used by
`nelisp--hosts-file-parse-line' above."
  (let ((path (or file "/etc/resolv.conf")))
    (and (file-exists-p path)
         (with-temp-buffer
           (insert-file-contents path)
           (catch 'nelisp--resolv-conf-found
             (dolist (line (split-string (buffer-string) "\n"))
               (let ((fields (split-string line nil t)))
                 (when (and (equal (car fields) "nameserver") (cadr fields))
                   (throw 'nelisp--resolv-conf-found (cadr fields)))))
             nil)))))

(defun nelisp--dns-resolver-ip ()
  (or nelisp-dns-resolver-ip (nelisp--resolv-conf-nameserver) "1.1.1.1"))

(defun nelisp--dns-u16-be (n)
  "2-byte big-endian encoding of N (0-65535), as a raw byte string.
`string' (scripts/nelisp-stdlib-prelude.el, char-to-string + concat under
the hood), NOT `unibyte-string' -- measured against this exact byte
range on `target/nelisp' (not assumed): `unibyte-string' mishandles byte
values >= 128 in this runtime's own native implementation
(`bf_unibyte_string'/`mut-str-finalize', scripts/nelisp-standalone-
build.el) -- (length (unibyte-string 129)) answers 0 and
(aref (unibyte-string 200 201 202) 0) answers 521, not 200 -- while
`string' round-trips the full 0-255 range correctly on the same binary.
A DNS header's flags/compression-pointer/RDATA bytes routinely need
values >= 128, so this substrate bug is load-bearing here even though it
is out of P0-P2's own scope to FIX (native, scripts/nelisp-standalone-
build.el -- a future doc's concern); this file works around it entirely
in elisp, no native change needed for Doc 194 itself."
  (string (logand (ash n -8) 255) (logand n 255)))

(defun nelisp--dns-encode-qname (name)
  "Encode NAME (a dotted hostname, e.g. \"example.com\") as a DNS QNAME:
each dot-separated label prefixed by its own length byte, terminated by
a zero length byte (RFC 1035 S4.1.2)."
  (apply #'concat
         (append
          (mapcar (lambda (label) (concat (string (length label)) label))
                  (split-string name "\\." t))
          (list (string 0)))))

(defvar nelisp--dns-query-id-counter 0)

(defun nelisp--dns-next-id ()
  "Return a 15-bit query ID (0-32767, not the full 16-bit range), cycling
so consecutive lookups do not all reuse ID 0 -- not a security property
for this synchronous, one-in-flight-request-at-a-time client, just makes
a captured trace easier to read.  Capped below 128*256 deliberately:
this runtime's elisp-level string constructors (`string'/`make-string'/
`char-to-string', and `unibyte-string', independently confirmed broken
for this exact range -- see `nelisp--dns-u16-be') treat every integer
argument as a CODEPOINT and UTF-8-encode it, so a byte VALUE >= 128
built this way becomes TWO raw wire bytes, not one, corrupting this
query's own framing.  Capping the ID's high byte below 128 keeps both ID
bytes in the ASCII range, where codepoint and raw-byte encoding coincide
-- the only place in this client's own OUTGOING message a byte >= 128
could otherwise appear (every other field -- flags, counts, QTYPE/
QCLASS, hostname labels -- is already < 128 by construction)."
  (setq nelisp--dns-query-id-counter (mod (1+ nelisp--dns-query-id-counter) 32768)))

(defun nelisp--dns-encode-query (name &optional qtype)
  "Return the raw DNS-over-TCP QUERY message for NAME: the 2-byte RFC
7766 length prefix, a 12-byte header (ID, flags = recursion desired,
QDCOUNT=1, AN/NS/ARCOUNT=0), and one question (QNAME QTYPE QCLASS=1,
RFC 1035 S4.1.1/S4.1.2).

QTYPE defaults to 1 (A); Doc 194 IPv6 phase passes 28 (AAAA,
`nelisp--dns-resolve-aaaa') for the SAME wire format -- only the two
QTYPE bytes differ.  Every caller before this phase omits QTYPE, so
its own A-record query bytes are unchanged."
  (let* ((qt (or qtype 1))
         (header (concat (nelisp--dns-u16-be (nelisp--dns-next-id))
                          (string 1 0)             ; flags: RD=1
                          (nelisp--dns-u16-be 1)   ; QDCOUNT
                          (nelisp--dns-u16-be 0)   ; ANCOUNT
                          (nelisp--dns-u16-be 0)   ; NSCOUNT
                          (nelisp--dns-u16-be 0))) ; ARCOUNT
         (question (concat (nelisp--dns-encode-qname name)
                            (nelisp--dns-u16-be qt)  ; QTYPE = A (1) or AAAA (28)
                            (nelisp--dns-u16-be 1)))  ; QCLASS = IN
         (message (concat header question)))
    (concat (nelisp--dns-u16-be (string-bytes message)) message)))

(defun nelisp--dns-byte (buf i)
  "Return the raw byte (0-255) at BUF[I], or signal a catchable
`nelisp-dns-error' instead of an uncaught out-of-bounds read -- Doc 194
P2's own exit criterion: a malformed/truncated response must be a
catchable condition, never an uncaught args-out-of-range from a bare
byte-index read past the end of BUF, and never a wild read.

`string-byte'/`string-bytes' (scripts/nelisp-standalone-build.el,
\"Doc 161: byte-level access + count for byte-IO (length is now chars)\"
per that primitive's own comment), NOT `aref'/`length' -- measured
against a REAL DNS-over-TCP response from a live resolver (not assumed):
`aref'/`length' decode every string as UTF-8 to find character
boundaries (`nl_str_charlen'/`nl_u8_decode', Doc 161's own documented,
intentional design -- this runtime has no separate unibyte string type
at all), so a raw byte >= 0x80 that happens to look like a UTF-8
continuation byte gets silently absorbed into the PRECEDING character
and a lead byte gets decoded into a multi-byte codepoint -- reading a
real response's flags byte 0x81 through `aref' returned 64, not 129, and
RDATA bytes came back merged into out-of-range values like 770. Wire
bytes arriving from a socket are stored byte-verbatim
(`nl_alloc_str', a plain memcpy, no encode/decode pass) -- it is only
`aref'/`length' that are UTF-8-aware on top of that byte-clean storage,
and `string-byte'/`string-bytes' read the same storage without going
through that decode at all.  This substrate limitation is out of P0-P2's
own scope to fix (native, scripts/nelisp-standalone-build.el -- a future
doc's concern); this file works around it entirely at the call site."
  (if (or (< i 0) (>= i (string-bytes buf)))
      (signal 'nelisp-dns-error (list "truncated DNS response" i (string-bytes buf)))
    (string-byte buf i)))

(defun nelisp--dns-u16-at (buf i)
  (+ (ash (nelisp--dns-byte buf i) 8) (nelisp--dns-byte buf (1+ i))))

(defun nelisp--dns-skip-name (buf i)
  "Return the offset just past the NAME field starting at BUF[I] (RFC
1035 S4.1.4): a run of length-prefixed labels ending either in a zero
length byte, or in a 2-byte compression pointer (the label's length byte
has both top bits set, 0xC0-0xFF).  A pointer always terminates the name
FIELD AT THIS POSITION -- the two bytes of the pointer itself are all
this occurrence of the field consumes; this client never needs the
POINTED-TO name text (it only extracts A-record RDATA, Doc 194 S3.2), so
there is no recursion into the pointer target and therefore no
compression LOOP possible in this walk at all.  Bounded regardless by
`nelisp--dns-byte''s own out-of-bounds guard: a label length that would
run off the end of BUF signals `nelisp-dns-error' instead of reading
past it."
  (let ((len (nelisp--dns-byte buf i)))
    (cond
     ((= len 0) (1+ i))
     ((= (logand len 192) 192) (+ i 2))
     (t (nelisp--dns-skip-name buf (+ i 1 len))))))

(defun nelisp--dns-parse-response (buf &optional qtype)
  "Parse BUF (one complete DNS-over-TCP response message, the 2-byte TCP
length prefix already stripped by the caller) and return the first
matching-QTYPE/IN-record address string, or nil if the answer section
has none \(NXDOMAIN and an empty ANCOUNT both land here, Doc 194 S3.2 --
neither is a parse ERROR).  Every offset computed while walking
QDCOUNT/ANCOUNT records goes through `nelisp--dns-byte'/`nelisp--dns-
skip-name', so a truncated or adversarially short RDLENGTH signals the
catchable `nelisp-dns-error' rather than reading out of bounds.

QTYPE defaults to 1 (A, 4-byte RDATA -> a dotted-decimal string, RDATA
read byte-by-byte exactly as before this phase).  Doc 194 IPv6 phase
passes 28 (AAAA, 16-byte RDATA -> a canonical IPv6 literal string via
`nelisp--ipv6-bytes-to-groups'+`nelisp--ipv6-unparse') for
`nelisp--dns-resolve-aaaa'.  Every caller before this phase omits
QTYPE, so its own only-type-1-matches condition and its own
dotted-decimal return shape for that case are both unchanged -- this
function's control flow and every A-record code path are untouched by
this addition, only a new sibling condition (QT = 28) sharing the same
bounds-checked walk."
  (let* ((qt (or qtype 1))
         (qdcount (nelisp--dns-u16-at buf 4))
         (ancount (nelisp--dns-u16-at buf 6))
         (pos 12))
    (dotimes (_ qdcount)
      (setq pos (+ (nelisp--dns-skip-name buf pos) 4)))
    (catch 'nelisp--dns-found
      (dotimes (_ ancount)
        (setq pos (nelisp--dns-skip-name buf pos))
        (let* ((rtype (nelisp--dns-u16-at buf pos))
               (rclass (nelisp--dns-u16-at buf (+ pos 2)))
               (rdlength (nelisp--dns-u16-at buf (+ pos 8)))
               (rdata-pos (+ pos 10)))
          (when (> (+ rdata-pos rdlength) (string-bytes buf))
            (signal 'nelisp-dns-error (list "RDATA runs past end of message" rdlength)))
          (when (and (= rtype 1) (= rtype qt) (= rclass 1) (= rdlength 4))
            (throw 'nelisp--dns-found
                   (format "%d.%d.%d.%d"
                           (nelisp--dns-byte buf rdata-pos)
                           (nelisp--dns-byte buf (+ rdata-pos 1))
                           (nelisp--dns-byte buf (+ rdata-pos 2))
                           (nelisp--dns-byte buf (+ rdata-pos 3)))))
          (when (and (= rtype 28) (= rtype qt) (= rclass 1) (= rdlength 16))
            (throw 'nelisp--dns-found
                   (nelisp--ipv6-unparse
                    (nelisp--ipv6-bytes-to-groups
                     (mapcar (lambda (k) (nelisp--dns-byte buf (+ rdata-pos k)))
                             (number-sequence 0 15))))))
          (setq pos (+ rdata-pos rdlength))))
      nil)))

(defun nelisp--socket-recv-exact (fd n)
  "Read exactly N bytes from FD via repeated reads --
TCP does not preserve message boundaries, so a single `recv' may return
fewer bytes than requested (Doc 194 S3.2).  Signals a catchable
`nelisp-dns-error' if the peer closes before N bytes arrive.  Byte
COUNTS throughout use `string-bytes', not `length' -- see
`nelisp--dns-byte''s own comment for why `length' (a UTF-8 character
count on this substrate) cannot be trusted for a raw wire buffer."
  (let ((acc "") (remaining n))
    (while (> remaining 0)
      (let ((chunk (nelisp--dns-receive fd remaining)))
        (when (or (null chunk) (= (string-bytes chunk) 0))
          (signal 'nelisp-dns-error
                  (list "connection closed before N bytes received" n (string-bytes acc))))
        (setq acc (concat acc chunk))
        (setq remaining (- remaining (string-bytes chunk)))))
    acc))

(defun nelisp--dns-receive (fd n)
  "Return at most N bytes from FD, or signal `nelisp-dns-error'.
Wait 5 seconds, resolv.conf(5)'s default, for them."
  (if (= (nelisp-net--poll fd 1 5000) 0)
      (signal 'nelisp-dns-error (list "name server timed out"))
    (let ((bytes (nelisp-net--receive fd n)))
      (if (stringp bytes) bytes
        (signal 'nelisp-dns-error (list "read failed" (- bytes)))))))

(defun nelisp--dns-exchange (resolver query)
  "Send QUERY to the name server RESOLVER over TCP and return its answer."
  (let* ((sa (nelisp-net--lisp-to-sockaddr
              (nelisp-net--literal-address resolver nelisp-dns-resolver-port)))
         (fd (nelisp-net--os "socket" (car sa) (logior 1 524288 2048) 0)))
    (when (< fd 0)
      (signal 'nelisp-dns-error (list "no socket" (- fd))))
    (unwind-protect
        (let ((rc (nelisp-net--connect-to fd sa t)))
          (when (and (= rc 0) (= (nelisp-net--poll fd 4 5000) 0))
            (setq rc 110))
          (when (= rc 0) (setq rc (nelisp-net--socket-error fd)))
          (unless (= rc 0)
            (signal 'nelisp-dns-error (list "name server unreachable" rc)))
          (nelisp-net--transmit fd query)
          (let* ((prefix (nelisp--socket-recv-exact fd 2))
                 (size (+ (ash (aref prefix 0) 8) (aref prefix 1))))
            (nelisp--socket-recv-exact fd size)))
      (nelisp-net--close fd))))

(defun nelisp--dns-resolve-a (name)
  "Resolve NAME's first A record over DNS-over-TCP/53 against
`nelisp--dns-resolver-ip', with `nelisp--dns-exchange'.  Returns an
IPv4 dotted-decimal string, or nil if the resolver answered with zero A
records -- NOT an error; the CALLER (`nelisp--resolve-host') is what
turns an overall nil (hosts file AND DNS both came up empty) into a
signalled `nelisp-dns-error'."
  (let* ((resolver (nelisp--dns-resolver-ip))
         (query (nelisp--dns-encode-query name))
         (msg (nelisp--dns-exchange resolver query)))
    (nelisp--dns-parse-response msg)))

(defun nelisp--dns-resolve-aaaa (name)
  "Doc 194 IPv6 phase: like `nelisp--dns-resolve-a' immediately above but
queries a type-28 (AAAA) record and returns a canonical IPv6 literal
string (`nelisp--ipv6-unparse') from the first matching answer, or nil
if the resolver answered with zero AAAA records -- NOT an error, same
convention as `nelisp--dns-resolve-a''s own nil case.  A SEPARATE
function reusing the SAME wire encoder/decoder
(`nelisp--dns-encode-query'/`nelisp--dns-parse-response', both extended
with a backward-compatible optional QTYPE above) rather than a
parameterized rewrite of `nelisp--dns-resolve-a' itself, so that
function's own control flow and A-record wire bytes stay untouched."
  (let* ((resolver (nelisp--dns-resolver-ip))
         (query (nelisp--dns-encode-query name 28))
         (msg (nelisp--dns-exchange resolver query)))
    (nelisp--dns-parse-response msg 28)))

(defun nelisp--resolve-host (host)
  "Return an IPv4 dotted-decimal string or \"localhost\" for HOST, ready
for `nelisp-socket-connect'/-listen (Doc 194 S3.2).  Fallback chain:
already-literal hosts (Phase A, feat/socket-primitives-p1, unchanged)
pass straight through; otherwise `/etc/hosts' (Phase B); otherwise
DNS-over-TCP/53 (Phase C).  Signals a catchable `nelisp-dns-error' when
NO phase resolves it -- never a hang, never a wrong-address connect (Doc
194 P1 exit criterion); a hard failure INSIDE Phase C (resolver
unreachable, malformed response) propagates its own `nelisp-dns-error'
unchanged, it is not re-wrapped as \"unresolvable\" here."
  (cond
   ((or (equal host "localhost") (nelisp--ipv4-dotted-p host)) host)
   ((nelisp--hosts-file-lookup host))
   ((nelisp--dns-resolve-a host))
   (t (signal 'nelisp-dns-error (list "unresolvable host" host)))))

(defun nelisp--net-effective-family (plist)
  "Doc 194 IPv6 phase (P7): decide whether a `make-network-process' PLIST
should route through the IPv6 path.  Real Emacs's own `:family' keyword
(measured Doc 194 S1.3) plus HOST-STRING auto-detection: an explicit
`:family \\='ipv6', or a `:host' that is ALREADY an IPv6 literal
(bracketed or not), both mean `ipv6'.  Anything else -- no `:family', or
`:family \\='ipv4', with a `:host' that is not an IPv6 literal -- means
`ipv4', routing through the EXACT SAME, unmodified code every existing
caller already used before this phase.  This function returning `ipv4'
must never change what happens next, only NAME what already happens --
the TOP CONSTRAINT this whole phase is built around."
  (let ((family (plist-get plist :family))
        (host (plist-get plist :host)))
    (if (or (eq family 'ipv6)
            (and (stringp host)
                 (nelisp--ipv6-literal-p (nelisp--ipv6-strip-brackets host))))
        'ipv6
      'ipv4)))

(defun nelisp--resolve-host-family (host family)
  "Doc 194 IPv6 phase (P7): like `nelisp--resolve-host' immediately above
-- Phase A/B/C's own SAME fallback chain and SAME catchable
`nelisp-dns-error' contract -- but FAMILY-aware, and used ONLY when
`nelisp--net-effective-family' has already decided `ipv6' (never called
for the default/`ipv4' case, so `nelisp--resolve-host' itself needs no
change and every existing caller's behavior is untouched).  FAMILY here
is always `\\='ipv6' in this phase's own callers, but the general
`a'/`aaaa' machinery below (typed hosts-file lookup, separate AAAA/A DNS
queries) is written to support `\\='ipv4' too, for symmetry and so a
`nelisp--net-effective-family' extension never needs to touch this
function's own logic again.

Dual-stack order for a NAME with no family hint reaching this function
at all would be AAAA-then-A (see the ordering below) -- but Doc 194 IPv6
phase's own callers (`make-network-process'/`nelisp--network-process-
connect-nowait') only ever invoke this with FAMILY bound, exactly
`\\='ipv6', because `nelisp--net-effective-family' has already gated the
call; this is recorded here as the general policy this function
implements, not as a currently-reachable no-hint code path.  This is a
deliberate, documented simplification of RFC 6724 (Default Address
Selection for IPv6) -- real `getaddrinfo(3)' with `AF_UNSPEC' queries
BOTH families and SORTS the combined candidate list by RFC 6724 sec 6's
destination-address-selection rules (source-address availability,
policy-table match, longest matching prefix, ...), which needs real
interface/route introspection this substrate does not have.
AAAA-first-then-A is the simpler convention RFC 6724 sec 10.3 itself
notes many implementations already use, and is what this substrate can
implement with only the primitives Doc 194 already has."
  (let ((stripped (nelisp--ipv6-strip-brackets host)))
    (cond
     ((nelisp--ipv6-literal-p stripped) stripped)
     ((and (not (eq family 'ipv6)) (or (equal host "localhost") (nelisp--ipv4-dotted-p host)))
      host)
     ((and (not (eq family 'ipv4)) (nelisp--hosts-file-lookup-typed host 'aaaa)))
     ((and (not (eq family 'ipv6)) (nelisp--hosts-file-lookup host)))
     ((and (not (eq family 'ipv4)) (nelisp--dns-resolve-aaaa host)))
     ((and (not (eq family 'ipv6)) (nelisp--dns-resolve-a host)))
     (t (signal 'nelisp-dns-error (list "unresolvable host" host family))))))

;;; Network processes (GNU process.c) ---------------------------------------
;; Sockets go through `nelisp-portable-syscall', whose socket names take
;; Linux's families, structures, options and errno values on every target; no
;; platform number belongs in this file.  Names are looked up with the C
;; library's getaddrinfo(3) where the runtime can call it, and in Lisp (hosts
;; file, then DNS) where it can't.  A network process is the
;; vector [network-process NAME STATUS FD PROPS], STATUS being the symbol
;; `process-status' answers: open, listen, connect, closed, failed or stop.

(defconst nelisp-net--errno-symbols
  '((2 . file-missing) (13 . permission-denied) (17 . file-already-exists))
  "Errno values GNU reports with a more specific condition than `file-error'.")

(defvar nelisp-net--processes nil
  "Network processes GNU would list in `process-list', newest first.")

(defvar nelisp-net--connect-counter 0
  "Number of accepted connections, GNU's `connect_counter'.")

(defvar nelisp-net--library nil
  "List (PID . TABLE) of resolved C functions, valid in this process only.")

(defvar nelisp-net--arena nil
  "Vector [PID BASE TOP], this process's memory for system call arguments.")

(defconst nelisp-net--arena-size 73728)

(defconst nelisp-net--chunk 65536
  "Most bytes handed to one read or write.")

(defconst nelisp-net--zeros (make-string 512 0))

(defconst nelisp-net--library-abi
  '((gnu/linux "libc.so.6" 24 10)
    (darwin "libSystem.B.dylib" 32 30)
    (windows-nt "ws2_32.dll" 32 23))
  "The C library's name lookup by `system-type'.
Each entry is (SYSTEM LIBRARY AI-ADDR AF-INET6): the library that has
getaddrinfo, the offset of ai_addr in struct addrinfo, and AF_INET6.")

(defconst nelisp-net--keys
  '(:filter :sentinel :buffer :log :contact :noquery :decoding :encoding
            :mark :pending :server :plist :carry :code :eof :nowait
            :socktype :datagram :lookup)
  "Property keys a network process stores for itself in slot 4.")

(defun nelisp-net--get (proc key)
  (cdr (assq key (aref proc 4))))

(defun nelisp-net--set (proc key value)
  (let ((cell (assq key (aref proc 4))))
    (if cell
        (setcdr cell value)
      (aset proc 4 (cons (cons key value) (aref proc 4)))))
  value)

(defun nelisp-net--os (name &optional a b c d e)
  "Call the socket operation NAME of `nelisp-portable-syscall'.
Return its result, or the negated Linux errno."
  (nelisp-portable-syscall name (or a 0) (or b 0) (or c 0) (or d 0) (or e 0)))

(defun nelisp-net--find-function (name)
  "Return the address of the C function NAME, or nil if it can't be called."
  (let ((library (car (cdr (assq system-type nelisp-net--library-abi)))))
    (condition-case nil
        (let ((address
               (if (eq system-type 'windows-nt)
                   (let ((module
                          (nelisp-net--with-cstring
                           (mapconcat (lambda (c) (string c 0))
                                      (concat library "\0") "")
                           (lambda (p) (nl-ffi-call "GetModuleHandleW" p)))))
                     (nelisp-net--with-cstring
                      name (lambda (p)
                             (nl-ffi-call "GetProcAddress" module p))))
                 (let ((handle (nelisp-net--with-cstring
                                library
                                (lambda (p) (nl-ffi-call "dlopen" p 2)))))
                   (nelisp-net--with-cstring
                    name (lambda (p) (nl-ffi-call "dlsym" handle p)))))))
          (and (integerp address) (/= address 0) address))
      (error nil))))

(defun nelisp-net--c-function (name)
  "Return the address of the C library's function NAME, or nil."
  (unless (and nelisp-net--library
               (eql (car nelisp-net--library) (emacs-pid)))
    (setq nelisp-net--library (list (emacs-pid))))
  (let ((entry (assoc name (cdr nelisp-net--library))))
    (unless entry
      (setq entry (cons name (nelisp-net--find-function name)))
      (setcdr nelisp-net--library (cons entry (cdr nelisp-net--library))))
    (cdr entry)))

(defun nelisp-net--map (size)
  "Return the address of SIZE bytes, the first 512 of them zero.
They come from one region per process, as a stack; callers release them
in reverse order, which `nelisp-net--with-memory' ensures."
  (unless (and nelisp-net--arena (eql (aref nelisp-net--arena 0) (emacs-pid)))
    (let ((base (nelisp-net--os "map" nelisp-net--arena-size)))
      (when (< base 0)
        (error "Cannot allocate %d bytes: errno %d"
               nelisp-net--arena-size (- base)))
      (setq nelisp-net--arena (vector (emacs-pid) base 0))))
  (let* ((top (aref nelisp-net--arena 2))
         (address (+ (aref nelisp-net--arena 1) top))
         (next (+ top (* 16 (/ (+ size 15) 16)))))
    ;; 512 bytes of slack take the zeros written past a small block.
    (when (> next (- nelisp-net--arena-size 512))
      (error "Network memory exhausted"))
    (aset nelisp-net--arena 2 next)
    (ptr-write-bytes address nelisp-net--zeros)
    address))

(defun nelisp-net--unmap (address _size)
  "Release ADDRESS, the newest block of `nelisp-net--map'."
  (aset nelisp-net--arena 2 (- address (aref nelisp-net--arena 1))))

(defun nelisp-net--poke-bytes (address string)
  "Write the bytes of STRING, in UTF-8 if it is multibyte, at ADDRESS."
  (ptr-write-bytes address (if (multibyte-string-p string)
                               (encode-coding-string string 'utf-8-unix t)
                             string)))

(defmacro nelisp-net--with-memory (spec &rest body)
  "Bind (VAR SIZE) to SIZE bytes while running BODY.
BODY must not run Lisp of the user, such as a filter."
  (declare (indent 1))
  (let ((size (make-symbol "size")))
    `(let* ((,size ,(cadr spec))
            (,(car spec) (nelisp-net--map ,size)))
       (unwind-protect (progn ,@body)
         (nelisp-net--unmap ,(car spec) ,size)))))

(defun nelisp-net--with-cstring (string function)
  (let ((n (string-bytes string)))
    (nelisp-net--with-memory (p (1+ n))
      (when (> n 0) (nelisp-net--poke-bytes p string))
      (ptr-write-u8 p n 0)
      (funcall function p))))

(defun nelisp-net--write-octets (ptr octets)
  (let ((i 0))
    (dolist (b octets)
      (ptr-write-u8 ptr i b)
      (setq i (1+ i)))))

(defun nelisp-net--read-octets (ptr n)
  (let ((i n) (out nil))
    (while (> i 0)
      (setq i (1- i))
      (setq out (cons (ptr-read-u8 ptr i) out)))
    out))

(defmacro nelisp-net--with-buffer (spec &rest body)
  "Like `nelisp-net--with-memory', but SIZE may exceed what the arena holds."
  (declare (indent 1))
  (let ((size (make-symbol "size")) (var (car spec)) (function (make-symbol "f")))
    `(let ((,size ,(cadr spec))
           (,function (lambda (,var) ,@body)))
       (if (<= ,size (1+ nelisp-net--chunk))
           (nelisp-net--with-memory (,var ,size) (funcall ,function ,var))
         (let ((,var (nelisp-net--os "map" ,size)))
           (when (< ,var 0)
             (error "Cannot allocate %d bytes: errno %d" ,size (- ,var)))
           (unwind-protect (funcall ,function ,var)
             (nelisp-net--os "unmap" ,var ,size)))))))

(defun nelisp-net--c-string (ptr)
  (let ((i 0))
    (while (/= (ptr-read-u8 ptr i) 0) (setq i (1+ i)))
    (decode-coding-string (ptr-read-bytes ptr i) 'utf-8 t)))

(defun nelisp-net--strerror (errno)
  "Return the system's message for ERRNO."
  (or (nelisp--errno-text errno)
      (let ((function (and (eq system-type 'gnu/linux)
                           (nelisp-net--c-function "strerror"))))
        (if function
            (nelisp-net--c-string (ptr-call function errno 0 0 0 0 0))
          (format "Unknown error %d" errno)))))

;;; Socket addresses

(defun nelisp-net--sockaddr-to-lisp (octets)
  "Return the Lisp form of the socket address OCTETS (conv_sockaddr_to_lisp)."
  (if (< (length octets) 2)
      ""
    (let ((family (+ (nth 0 octets) (* 256 (nth 1 octets))))
          (v (vconcat octets)))
      (cond
       ((= family 2)
        (vector (aref v 4) (aref v 5) (aref v 6) (aref v 7)
                (+ (* 256 (aref v 2)) (aref v 3))))
       ((= family 10)
        (let ((out (make-vector 9 0)) (i 0))
          (while (< i 8)
            (aset out i (+ (* 256 (aref v (+ 8 (* 2 i))))
                           (aref v (+ 9 (* 2 i)))))
            (setq i (1+ i)))
          (aset out 8 (+ (* 256 (aref v 2)) (aref v 3)))
          out))
       ((= family 1)
        (let ((path (cdr (cdr octets))) (out nil))
          (if (and path (/= (car path) 0))
              (while (and path (/= (car path) 0))
                (setq out (cons (car path) out) path (cdr path)))
            (setq out (reverse path) path nil))
          (apply #'unibyte-string (nreverse out))))
       (t (cons family (vconcat (cdr (cdr octets)))))))))

(defun nelisp-net--bytes-p (x)
  (and (integerp x) (>= x 0) (< x 256)))

(defun nelisp-net--lisp-to-sockaddr (address)
  "Return (FAMILY . OCTETS) for the Lisp socket ADDRESS, or nil if malformed."
  (cond
   ((stringp address)
    (let ((path (append (encode-coding-string address 'utf-8 t) nil)))
      (and (< (length path) 108)
           (cons 1 (append (list 1 0) path
                           (make-list (- 108 (length path)) 0))))))
   ((and (vectorp address) (= (length address) 5))
    (let ((port (aref address 4)) (ip (append address nil)))
      (and (integerp port) (>= port 0) (< port 65536)
           (nelisp-net--bytes-p (nth 0 ip)) (nelisp-net--bytes-p (nth 1 ip))
           (nelisp-net--bytes-p (nth 2 ip)) (nelisp-net--bytes-p (nth 3 ip))
           (cons 2 (list 2 0 (ash port -8) (logand port 255)
                         (nth 0 ip) (nth 1 ip) (nth 2 ip) (nth 3 ip)
                         0 0 0 0 0 0 0 0)))))
   ((and (vectorp address) (= (length address) 9))
    (let ((port (aref address 8)) (octets nil) (i 0) (ok t))
      (while (< i 8)
        (let ((g (aref address i)))
          (if (and (integerp g) (>= g 0) (< g 65536))
              (setq octets (cons (logand g 255) (cons (ash g -8) octets)))
            (setq ok nil)))
        (setq i (1+ i)))
      (and ok (integerp port) (>= port 0) (< port 65536)
           (cons 10 (append (list 10 0 (ash port -8) (logand port 255) 0 0 0 0)
                            (nreverse octets)
                            (list 0 0 0 0))))))
   (t nil)))

;;; Name lookup

(defun nelisp-net--addrinfo-list (head)
  "Return the ((PROTOCOL . ADDRESS)...) of the struct addrinfo list HEAD."
  (let* ((abi (cdr (cdr (assq system-type nelisp-net--library-abi))))
         (inet6 (car (cdr abi)))
         (out nil)
         (ai head))
    (while (/= ai 0)
      (let ((family (ptr-read-u32 ai 4)))
        (when (or (= family 2) (= family inet6))
          (let ((octets (nelisp-net--read-octets (ptr-read-u64 ai (car abi))
                                                 (ptr-read-u32 ai 16))))
            (when (= family inet6)
              (setq octets (cons 10 (cons 0 (cdr (cdr octets))))))
            (setq out (cons (cons (ptr-read-u32 ai 12)
                                  (nelisp-net--sockaddr-to-lisp octets))
                            out)))))
      (setq ai (ptr-read-u64 ai 40)))
    (nreverse out)))

(defconst nelisp-net--windows-gai-messages
  '((10047 . "Address family for hostname not supported")
    (10109 . "Servname not supported for ai_socktype")
    (11001 . "Name or service not known")
    (11002 . "Temporary failure in name resolution")
    (11003 . "Non-recoverable failure in name resolution"))
  "Winsock getaddrinfo codes and the message GNU reports for that failure.
ws2_32 exports no gai_strerror.")

(defun nelisp-net--gai-message (code)
  "Return the message of the getaddrinfo(3) error CODE, a C int."
  (let ((function (nelisp-net--c-function "gai_strerror")))
    (setq code (logand code #xffffffff))
    (cond
     (function
      (nelisp-net--c-string
       (ptr-call function
                 (if (>= code #x80000000) (- code #x100000000) code)
                 0 0 0 0 0)))
     ((cdr (assq code nelisp-net--windows-gai-messages)))
     (t "Name or service not known"))))

(defun nelisp-net--getaddrinfo (host service family socktype flags)
  "Look up HOST and SERVICE, strings or nil.
Return (ok (PROTOCOL . ADDRESS)...) or (error . MESSAGE)."
  (if (not (nelisp-net--c-function "getaddrinfo"))
      (nelisp-net--resolve-in-lisp host service family socktype flags)
    (nelisp-net--with-memory (hints 48)
      (ptr-write-u32 hints 0 flags)
      (ptr-write-u32 hints 4 (if (= family 10)
                                 (nth 3 (assq system-type
                                              nelisp-net--library-abi))
                               family))
      (ptr-write-u32 hints 8 socktype)
      (nelisp-net--with-memory (result 8)
        (let* ((call
                (lambda (h s)
                  (ptr-call (nelisp-net--c-function "getaddrinfo")
                            h s hints result 0 0)))
               (rc (nelisp-net--with-cstring
                    host
                    (lambda (h)
                      (if service
                          (nelisp-net--with-cstring
                           service (lambda (s) (funcall call h s)))
                        (funcall call h 0))))))
          ;; The C int comes back in the low half of the register.
          (setq rc (logand rc #xffffffff))
          (if (/= rc 0)
              (cons 'error (nelisp-net--gai-message rc))
            (let ((head (ptr-read-u64 result 0)))
              (prog1 (cons 'ok (nelisp-net--addrinfo-list head))
                (ptr-call (nelisp-net--c-function "freeaddrinfo")
                          head 0 0 0 0 0)))))))))

;; The same without a C library: a static executable, or a target whose
;; runtime has no foreign calls.

(defun nelisp-net--service-port (service socktype)
  "Return the port number of the string SERVICE, or nil if unknown."
  (cond
   ((null service) 0)
   ((string-match-p "\\`[0-9]+\\'" service)
    (logand (string-to-number service) 65535))
   ((not (file-readable-p "/etc/services")) nil)
   (t
    (let ((wanted (if (= socktype 2) "udp" "tcp"))
          (port nil))
      (dolist (line (split-string
                     (nelisp--syscall-read-file "/etc/services") "\n" t))
        (let ((words (split-string (car (split-string line "#")) nil t)))
          (when (and (null port) (member service (cons (car words)
                                                       (cdr (cdr words)))))
            (let ((spec (split-string (or (car (cdr words)) "") "/")))
              (when (equal (car (cdr spec)) wanted)
                (setq port (string-to-number (car spec))))))))
      port))))

(defun nelisp-net--literal-address (host port)
  "Return the socket address the numeric HOST means with PORT, or nil."
  (cond
   ((nelisp--ipv4-dotted-p host)
    (let ((bytes (mapcar #'string-to-number (split-string host "\\."))))
      (and (<= (apply #'max bytes) 255) (vconcat bytes (list port)))))
   ((nelisp--ipv6-literal-p host)
    (vconcat (nelisp--ipv6-parse host) (list port)))))

(defun nelisp-net--resolve-in-lisp (host service family socktype flags)
  "Do what `nelisp-net--getaddrinfo' describes without the C library."
  (let* ((port (nelisp-net--service-port service socktype))
         (literal (and port (nelisp-net--literal-address host port)))
         (found nil))
    (cond
     ((null port)
      (cons 'error "Servname not supported for ai_socktype"))
     (literal
      (if (memq family (list 0 (if (= (length literal) 5) 2 10)))
          (list 'ok (cons 0 literal))
        (cons 'error "Address family for hostname not supported")))
     ((/= (logand flags 4) 0) (cons 'error "Name or service not known"))
     (t
      (dolist (try '((10 "::1" aaaa nelisp--dns-resolve-aaaa)
                     (2 "127.0.0.1" a nelisp--dns-resolve-a)))
        (when (memq family (list 0 (car try)))
          (let ((text (or (nelisp--hosts-file-lookup-typed host (nth 2 try))
                          (and (equal host "localhost") (nth 1 try))
                          (condition-case nil
                              (funcall (nth 3 try) host)
                            (error nil)))))
            (when text
              (setq found (cons (cons 0 (nelisp-net--literal-address text port))
                                found))))))
      (if found
          (cons 'ok (nreverse found))
        (cons 'error "Name or service not known"))))))

(defun nelisp-net--lookup-message (host service message)
  (format "%s/%s %s" host (or service "0") message))

(defun nelisp-net--check-ascii (host)
  (unless (= (string-bytes host) (length host))
    (error "Non-ASCII hostname %s detected, please use `puny-encode-domain'"
           host)))

(when (fboundp 'nl-ffi-call)
  (defun network-lookup-address-info (name &optional family hints)
    "Look up Internet Protocol (IP) address info of NAME.
FAMILY nil means IPv4 and IPv6, `ipv4' or `ipv6' only that one.
HINTS `numeric' treats NAME as a numeric address.  Return a list of
address vectors, or nil if the lookup failed (the message is logged)."
    (unless (stringp name) (signal 'wrong-type-argument (list 'stringp name)))
    (let ((af (cond ((null family) 0) ((eq family 'ipv4) 2)
                    ((eq family 'ipv6) 10)
                    (t (error "Unsupported family"))))
          (flags (cond ((null hints) 0) ((eq hints 'numeric) 4)
                       (t (error "Unsupported hints value")))))
      (nelisp-net--check-ascii name)
      (let ((res (if (> (length name) 1025)
                     ;; NI_MAXHOST: the C library rejects such a name.
                     (cons 'error -2)
                   (nelisp-net--getaddrinfo name nil af 2 flags))))
        (if (eq (car res) 'error)
            (progn
              (message "%s" (nelisp-net--lookup-message name nil (cdr res)))
              nil)
          (mapcar #'cdr (cdr res)))))))

;; The lookup of `:nowait' is the C library's getaddrinfo_a(3), as in GNU;
;; where the library lacks it the name is looked up at once, as GNU does.
;; A request is one mapping of memory: struct gaicb (56 bytes), the list of
;; one pointer at 56, the hints at 64, then the host and the service.

(defconst nelisp-net--lookup-size 8192)

(defun nelisp-net--async-lookup-p (host service)
  (and (eq system-type 'gnu/linux)
       (< (+ (string-bytes host) (string-bytes service) 128)
          nelisp-net--lookup-size)
       (nelisp-net--c-function "getaddrinfo_a")
       (nelisp-net--c-function "gai_error")
       t))

(defun nelisp-net--gai (name a &optional b c d)
  "Call the C function NAME, which returns an int."
  (let ((rc (logand (ptr-call (nelisp-net--c-function name)
                              a (or b 0) (or c 0) (or d 0) 0 0)
                    #xffffffff)))
    (if (>= rc #x80000000) (- rc #x100000000) rc)))

(defun nelisp-net--start-lookup (proc host service family socktype)
  "Start looking up HOST and SERVICE for PROC, which connects when done."
  (let ((block (nelisp-net--os "map" nelisp-net--lookup-size)))
    (when (< block 0)
      (error "Cannot allocate %d bytes: errno %d"
             nelisp-net--lookup-size (- block)))
    (let* ((name (+ block 112))
           (port (+ name (string-bytes host) 1)))
      (nelisp-net--poke-bytes name host)
      (nelisp-net--poke-bytes port service)
      (ptr-write-u32 block 68 family)
      (ptr-write-u32 block 72 socktype)
      (ptr-write-u64 block 0 name)
      (ptr-write-u64 block 8 port)
      (ptr-write-u64 block 16 (+ block 64))
      (ptr-write-u64 block 56 block)
      (let ((rc (nelisp-net--gai "getaddrinfo_a" 1 (+ block 56) 1)))
        (unless (= rc 0)
          (nelisp-net--os "unmap" block nelisp-net--lookup-size)
          (error "%s/%s getaddrinfo_a error %d" host service rc))))
    (nelisp-net--set proc :lookup block)
    (aset proc 2 'connect)))

(defun nelisp-net--release-lookup (proc)
  "Free the finished request of PROC; return its address list."
  (let* ((block (nelisp-net--get proc :lookup))
         (head (ptr-read-u64 block 24))
         (out nil))
    (when (/= head 0)
      (setq out (nelisp-net--addrinfo-list head))
      (ptr-call (nelisp-net--c-function "freeaddrinfo") head 0 0 0 0 0))
    (nelisp-net--os "unmap" block nelisp-net--lookup-size)
    (nelisp-net--set proc :lookup nil)
    out))

(defun nelisp-net--cancel-lookup (proc)
  "Stop the lookup of PROC, waiting for one that can't be stopped."
  (let ((block (nelisp-net--get proc :lookup)))
    (when block
      ;; EAI_NOTCANCELED -102, EAI_INPROGRESS -100
      (when (= (nelisp-net--gai "gai_cancel" block) -102)
        (while (= (nelisp-net--gai "gai_error" block) -100)
          (nelisp-async-core--nanosleep 0.002)))
      (nelisp-net--release-lookup proc))))

(defun nelisp-net--check-lookup (proc)
  "Connect PROC if its name lookup has finished (GNU `check_for_dns')."
  (let* ((block (nelisp-net--get proc :lookup))
         (rc (nelisp-net--gai "gai_error" block)))
    (unless (= rc -100)
      (let* ((host (nelisp-net--c-string (+ block 112)))
             (addrinfos (nelisp-net--release-lookup proc)))
        (if (/= rc 0)
            (nelisp-net--fail proc (format "Name lookup of %s failed" host))
          (condition-case err
              (nelisp-net--open-socket
               proc addrinfos nil (/= (nelisp-net--socktype proc) 2) 5)
            (error (nelisp-net--fail proc (error-message-string err))))
          (unless (>= (aref proc 3) 0)
            (setq nelisp-process-adapter--live
                  (delq proc nelisp-process-adapter--live))))))))

(defun nelisp-net--wait-lookup (proc)
  (while (nelisp-net--get proc :lookup)
    (nelisp-process-adapter--wait nil 0 10 nil)))

;;; Socket operations

(defun nelisp-net--socktype (proc)
  "Return the socket type of PROC: 1 stream, 2 datagram, 5 seqpacket."
  (or (nelisp-net--get proc :socktype) 1))

(defun nelisp-net--close (fd)
  (when (and (integerp fd) (>= fd 0))
    (nelisp-net--os "sclose" fd)))

(defun nelisp-net--poll (fd events &optional timeout)
  "Return the events pending on FD among EVENTS.
Wait TIMEOUT milliseconds for one; the default is 0."
  (nelisp-net--with-memory (p 32)
    (max 0 (nelisp-net--os "pollfd" fd events (or timeout 0) p))))

(defun nelisp-net--socket-error (fd)
  "Return the pending SO_ERROR of FD."
  (nelisp-net--with-memory (p 8)
    (ptr-write-u32 p 4 4)
    (let ((rc (nelisp-net--os "getopt" fd 1 4 p (+ p 4))))
      (if (< rc 0) (- rc) (ptr-read-u32 p 0)))))

(defun nelisp-net--setsockopt (fd level option value)
  (nelisp-net--with-memory (p 8)
    (ptr-write-u32 p 0 (logand value #xffffffff))
    (nelisp-net--os "setopt" fd level option p 4)))

(defun nelisp-net--own (fd)
  "Make the socket FD non-blocking, and free of SIGPIPE on macOS."
  (when (eq system-type 'darwin)
    (nelisp-net--setsockopt fd 1 4130 1))
  (nelisp-net--os "nblock" fd))

(defun nelisp-net--name-of (fd operation)
  "Return the address OPERATION, \"lname\" or \"rname\", gives for FD."
  (nelisp-net--with-memory (p 136)
    (ptr-write-u32 p 128 128)
    (when (= (nelisp-net--os operation fd p (+ p 128)) 0)
      (nelisp-net--sockaddr-to-lisp
       (nelisp-net--read-octets p (min 128 (ptr-read-u32 p 128)))))))

(defun nelisp-net--with-sockaddr (address function)
  "Call FUNCTION with a pointer and length for the Lisp socket ADDRESS."
  (let ((octets (cdr address)))
    (nelisp-net--with-memory (p (1+ (length octets)))
      (nelisp-net--write-octets p octets)
      (funcall function p (length octets)))))

(defun nelisp-net--signal-errno (message errno &optional data)
  "Signal the condition GNU's `report_file_errno' raises."
  (let ((symbol (or (cdr (assq errno nelisp-net--errno-symbols)) 'file-error)))
    (signal symbol
            (if (eq symbol 'file-already-exists)
                (cons (nelisp-net--strerror errno) data)
              (cons message (cons (nelisp-net--strerror errno) data))))))

;;; Sockets for `make-network-process'

(defconst nelisp-net--socket-options
  '((:broadcast bool 6) (:dontroute bool 5) (:keepalive bool 9)
    (:linger linger 13) (:oobinline bool 10) (:priority int 12)
    (:reuseaddr bool 2)))

(defun nelisp-net--set-options (fd contact)
  "Apply the network options in CONTACT to FD; return the ones set."
  (let ((params contact) (set nil))
    (while params
      (let* ((key (car params))
             (val (car (cdr params)))
             (option (assq key nelisp-net--socket-options)))
        (when option
          (let ((rc (cond
                     ((eq (nth 1 option) 'bool)
                      (nelisp-net--setsockopt fd 1 (nth 2 option) (if val 1 0)))
                     ((eq (nth 1 option) 'int)
                      (unless (integerp val)
                        (error "Bad option value for %s" key))
                      (nelisp-net--setsockopt fd 1 (nth 2 option) val))
                     (t
                      (nelisp-net--with-memory (p 8)
                        (ptr-write-u32 p 0 (if val 1 0))
                        (ptr-write-u32 p 4 (if (integerp val) val 0))
                        (nelisp-net--os "setopt" fd 1 13 p 8))))))
            (when (< rc 0)
              (nelisp-net--signal-errno "Cannot set network option" (- rc)
                                        (list key val))))
          (setq set (cons key set))))
      (setq params (cdr (cdr params))))
    set))

(defun nelisp-net--wait-connect (fd)
  "Wait for the interrupted connect of FD and return its errno."
  (while (= (nelisp-net--poll fd 4 100) 0))
  (nelisp-net--socket-error fd))

(defun nelisp-net--listen-on (proc s sa address backlog)
  "Bind and listen socket S for PROC at SA.  Return the bound ADDRESS."
  (let ((rc (nelisp-net--with-sockaddr
             sa (lambda (p n) (nelisp-net--os "bind" s p n)))))
    (when (< rc 0)
      (nelisp-net--signal-errno "Cannot bind server socket" (- rc))))
  (when (and (/= (car sa) 1) (eql (aref address (1- (length address))) 0))
    (let ((bound (nelisp-net--name-of s "lname")))
      (when bound
        (setq address bound)
        (nelisp-net--set proc :contact
                         (plist-put (nelisp-net--get proc :contact)
                                    :service
                                    (aref bound (1- (length bound))))))))
  (unless (= (nelisp-net--socktype proc) 2)
    (let ((rc (nelisp-net--os "listen" s backlog)))
      (when (< rc 0)
        (nelisp-net--signal-errno "Cannot listen on server socket" (- rc)))))
  address)

(defun nelisp-net--connect-to (s sa nowait)
  "Connect socket S to SA.  Return 0 on success, else the errno."
  (let ((rc (nelisp-net--with-sockaddr
             sa (lambda (p n) (nelisp-net--os "connect" s p n)))))
    (cond
     ((or (= rc 0) (= rc -106)) 0)
     ((and nowait (= rc -115)) 0)
     ((= rc -4) (nelisp-net--wait-connect s))
     (t (- rc)))))

(defun nelisp-net--try-address (proc addrinfo server nowait backlog)
  "Try ADDRINFO (PROTOCOL . ADDRESS) for PROC.
Return (FD . ADDRESS), or the errno of the failure."
  (let* ((address (cdr addrinfo))
         (sa (nelisp-net--lisp-to-sockaddr address))
         (socktype (nelisp-net--socktype proc))
         (s (nelisp-net--os "socket" (car sa)
                            (logior socktype 524288 (if nowait 2048 0))
                            (car addrinfo)))
         (result nil))
    (if (< s 0)
        (- s)
      (unwind-protect
          ;; GNU neither connects a datagram client nor sets its options.
          (let ((set (and (or server (/= socktype 2))
                          (nelisp-net--set-options
                           s (nelisp-net--get proc :contact)))))
            (cond
             (server
              ;; Not on Windows: there SO_REUSEADDR lets a second socket take
              ;; a port which another one listens on, and GNU leaves it unset.
              (when (and (/= (car sa) 1) (not (eq system-type 'windows-nt))
                         (not (memq :reuseaddr set)))
                (nelisp-net--setsockopt s 1 2 1))
              (setq result (cons s (nelisp-net--listen-on
                                    proc s sa address backlog))))
             ((= socktype 2) (setq result (cons s address)))
             (t (let ((errno (nelisp-net--connect-to s sa nowait)))
                  (setq result (if (= errno 0) (cons s address) errno))))))
        (unless (consp result) (nelisp-net--close s)))
      result)))

(defun nelisp-net--open-socket (proc addrinfos server nowait backlog)
  "Connect or listen PROC on the first usable of ADDRINFOS.
ADDRINFOS is a list of (PROTOCOL . ADDRESS)."
  (let ((result 0))
    (while (and addrinfos (not (consp result)))
      (setq result (nelisp-net--try-address proc (car addrinfos)
                                            server nowait backlog)
            addrinfos (cdr addrinfos)))
    (if (consp result)
        (let ((fd (car result))
              (address (cdr result))
              (contact nil))
          (aset proc 3 fd)
          (nelisp-net--own fd)
          (setq contact (plist-put (nelisp-net--get proc :contact)
                                   (if server :local :remote) address))
          (unless server
            (let ((local (nelisp-net--name-of fd "lname")))
              (when local (setq contact (plist-put contact :local local)))))
          (nelisp-net--set proc :contact contact)
          (when (= (nelisp-net--socktype proc) 2)
            (nelisp-net--set-datagram proc address server contact))
          (cond ((= (nelisp-net--socktype proc) 2) (aset proc 2 'open))
                (server (aset proc 2 'listen))
                (nowait (nelisp-net--set proc :pending addrinfos)
                        (aset proc 2 'connect))
                (t (aset proc 2 'open))))
      (if nowait
          (progn
            (aset proc 2 'failed)
            (nelisp-net--set proc :code result))
        (nelisp-net--signal-errno
         (if server "make server process failed" "make client process failed")
         result (nelisp-net--get proc :contact))))))

(defun nelisp-net--set-datagram (proc address server contact)
  "Record the partner of the datagram PROC, whose socket has ADDRESS.
It is the octets of a socket address as long as ADDRESS's: a server's
are zero, or those of :remote in CONTACT, until a datagram arrives."
  (let* ((octets (cdr (nelisp-net--lisp-to-sockaddr address)))
         (remote (and server (plist-get contact :remote)
                      (nelisp-net--lisp-to-sockaddr
                       (plist-get contact :remote)))))
    (nelisp-net--set
     proc :datagram
     (cond ((not server) octets)
           ((and remote (= (car remote) (car octets))
                 (= (length (cdr remote)) (length octets)))
            (cdr remote))
           (t (make-list (length octets) 0))))))

;;; Process objects

(defun nelisp-net--unique-name (name)
  "Return NAME, or NAME<N> when a live process already has it (GNU)."
  (if (not (and (fboundp 'process-list)))
      name
    ;; List the names once: `get-process' for every candidate rebuilds the
    ;; process list each time, which is cubic over many connections.
    (let ((taken (mapcar (lambda (process)
                           (if (nelisp--network-process-p process)
                               (aref process 1)
                             (process-name process)))
                         (process-list)))
          (candidate name) (i 0))
      (while (member candidate taken)
        (setq i (1+ i) candidate (format "%s<%d>" name i)))
      candidate)))

(defun nelisp-net--register (proc)
  ;; An editor image has the accessors; a plain start gets them here.
  (unless (get 'process-name 'nelisp-net--wrapper)
    (nelisp-net-install-accessors))
  (setq nelisp-net--processes (cons proc nelisp-net--processes))
  (setq nelisp-process-adapter--live (cons proc nelisp-process-adapter--live))
  proc)

(defun nelisp-net--unregister (proc)
  (setq nelisp-net--processes (delq proc nelisp-net--processes))
  (setq nelisp-process-adapter--live (delq proc nelisp-process-adapter--live)))

(defun nelisp-net--deactivate (proc)
  "Close the descriptor of PROC (GNU `deactivate_process')."
  (nelisp-net--cancel-lookup proc)
  (when (and (nelisp-net--get proc :transport) (fboundp 'gnutls-deinit))
    (gnutls-deinit proc))
  (nelisp-net--close (aref proc 3))
  (aset proc 3 -1)
  (setq nelisp-process-adapter--live (delq proc nelisp-process-adapter--live)))

(defun nelisp-net--attach-mark (proc buffer)
  "Point PROC's output marker at the end of BUFFER."
  (let ((mark (or (nelisp-net--get proc :mark)
                  (nelisp-net--set proc :mark (make-marker)))))
    (if (and buffer (buffer-live-p buffer))
        (with-current-buffer buffer
          (set-marker mark (point-max) buffer))
      (set-marker mark nil))
    mark))

(defun nelisp-net--default-coding (coding)
  "Return CODING, or UTF-8 where GNU's locale setup would have chosen it.
The standalone runtime leaves `undecided-unix' as the default decoding in
a UTF-8 locale, where GNU has `utf-8-unix'."
  (if (and (eq coding 'undecided-unix)
           (boundp 'locale-coding-system) locale-coding-system
           (eq (coding-system-base locale-coding-system) 'utf-8))
      'utf-8-unix
    coding))

(defun nelisp-net--set-coding (proc contact host service name buffer)
  "Choose the coding systems (GNU `set_network_socket_coding_system')."
  (let ((tem (plist-get contact :coding))
        (found t)
        (operation
         (lambda ()
           (and host service (fboundp 'find-operation-coding-system)
                (find-operation-coding-system
                 'open-network-stream name buffer host service))))
        (default (and (boundp 'default-process-coding-system)
                      (consp default-process-coding-system)
                      default-process-coding-system))
        (unibyte (and buffer
                      (not (buffer-local-value 'enable-multibyte-characters
                                               buffer))))
        (decoding nil)
        (encoding nil))
    (cond
     (tem (setq decoding (if (consp tem) (car tem) tem)))
     ((and (boundp 'coding-system-for-read) coding-system-for-read)
      (setq decoding coding-system-for-read))
     (unibyte (setq decoding nil))
     (t (setq found (funcall operation))
        (setq decoding (cond ((consp found) (car found))
                             (default
                              (nelisp-net--default-coding (car default)))))))
    (cond
     (tem (setq encoding (if (consp tem) (cdr tem) tem)))
     ((and (boundp 'coding-system-for-write) coding-system-for-write)
      (setq encoding coding-system-for-write))
     ((and (boundp 'enable-multibyte-characters)
           (not enable-multibyte-characters))
      (setq encoding nil))
     (t (when (eq found t) (setq found (funcall operation)))
        (setq encoding (cond ((consp found) (cdr found))
                             (default (cdr default))))))
    ;; The bare reader has no coding system table.
    (when (fboundp 'check-coding-system)
      (when decoding (check-coding-system decoding))
      (when encoding (check-coding-system encoding)))
    (nelisp-net--set proc :decoding decoding)
    (nelisp-net--set proc :encoding encoding)))

(defun nelisp-net--new (name contact)
  "Make and return an unregistered network process from CONTACT."
  (let ((proc (nelisp--make-network-process-object
               (nelisp-net--unique-name name) 'closed -1)))
    (nelisp-net--set proc :contact contact)
    proc))

(defun nelisp-net--make (args)
  "Implement `make-network-process' on the keyword list ARGS."
  (when args
    (when (= (% (length args) 2) 1)
      (signal 'error '("Odd number of arguments")))
    (let* ((contact (copy-sequence args))
           (name (plist-get contact :name))
           (server (plist-get contact :server))
           (nowait (and (plist-get contact :nowait) t))
           (type (plist-get contact :type))
           (socktype 1)
           (lookup nil)
           (tls (plist-get contact :tls-parameters))
           (family 0)
           (host nil)
           (service nil)
           (addrinfos nil)
           (address nil))
      (setq socktype (cond ((null type) 1) ((eq type 'datagram) 2)
                           ((eq type 'seqpacket) 5)
                           (t (error "Unsupported connection type"))))
      (unless name (error "Missing :name keyword parameter"))
      (unless (stringp name) (signal 'wrong-type-argument (list 'stringp name)))
      (when (and server nowait)
        (error "`:server' is incompatible with `:nowait'"))
      (unless (listp tls) (signal 'wrong-type-argument (list 'listp tls)))
      (setq address (plist-get contact (if server :local :remote)))
      (if address
          (let ((sa (nelisp-net--lisp-to-sockaddr address)))
            (unless sa (error "Malformed :address"))
            (setq addrinfos (list (cons 0 address))))
        (let ((tem (plist-get contact :family)))
          (setq family (cond ((null tem) 0) ((eq tem 'local) 1)
                             ((eq tem 'ipv6) 10) ((eq tem 'ipv4) 2)
                             ((integerp tem) tem)
                             (t (error "Unknown address family")))))
        (setq service (plist-get contact :service)
              host (plist-get contact :host))
        (cond
         ((null host)
          (unless (= family 1)
            (setq host (if (= family 10) "::1" "127.0.0.1"))))
         (t (when (eq host 'local)
              (setq host (if (= family 10) "::1" "127.0.0.1")))
            (unless (stringp host)
              (signal 'wrong-type-argument (list 'stringp host)))))
        (if (= family 1)
            (progn
              (when host
                (message ":family local ignores the :host property")
                (setq contact (plist-put contact :host nil)
                      host nil))
              (unless (stringp service)
                (signal 'wrong-type-argument (list 'stringp service)))
              (when (<= 108 (string-bytes service))
                (error "Service name too long"))
              (setq addrinfos (list (cons 0 service))))
          (let ((port (cond ((eq service t) "0")
                            ((integerp service) (number-to-string service))
                            ((stringp service) service)
                            (t (signal 'wrong-type-argument
                                       (list 'stringp service))))))
            (nelisp-net--check-ascii host)
            (if (and nowait (not server)
                     (nelisp-net--async-lookup-p host port))
                (setq lookup (list host port
                                   (if (= family 10) 10 family) socktype))
              (let ((res (nelisp-net--getaddrinfo host port family socktype 0)))
                (when (eq (car res) 'error)
                  (error "%s" (nelisp-net--lookup-message
                               host port (cdr res))))
                (setq addrinfos (cdr res)))))))
      (let* ((buffer (plist-get contact :buffer))
             (buffer (and buffer (get-buffer-create buffer)))
             (proc (nelisp-net--new name contact)))
        (nelisp-net--set proc :plist (copy-sequence (plist-get contact :plist)))
        (nelisp-net--set proc :buffer buffer)
        (nelisp-net--set proc :filter (plist-get contact :filter))
        (nelisp-net--set proc :sentinel (plist-get contact :sentinel))
        (nelisp-net--set proc :log (plist-get contact :log))
        (nelisp-net--set proc :noquery (and (plist-get contact :noquery) t))
        (nelisp-net--set proc :server server)
        (nelisp-net--set proc :socktype socktype)
        (nelisp-net--set-coding proc contact host service name buffer)
        (if lookup
            (apply #'nelisp-net--start-lookup proc lookup)
          (nelisp-net--open-socket
           proc addrinfos server (and nowait (not server) (/= socktype 2))
           (if (integerp server) server 5)))
        (nelisp-net--attach-mark proc buffer)
        (when (and (plist-get contact :stop) (not (eq (aref proc 2) 'connect)))
          (nelisp-net--set proc :stopped t))
        (nelisp-net--register proc)
        (when (eq (aref proc 2) 'failed)
          (setq nelisp-process-adapter--live
                (delq proc nelisp-process-adapter--live)))
        (when (and tls (not server))
          (nelisp-net--start-tls proc tls))
        proc))))

;;; Status, filters and sentinels

(defun nelisp-net--status (proc)
  (if (and (nelisp-net--get proc :stopped) (not (eq (aref proc 2) 'closed)))
      'stop
    (aref proc 2)))

(defun nelisp-net--status-message (proc)
  "Return GNU's `status_message' for PROC."
  (cond
   ((eq (aref proc 2) 'closed)
    (if (eql (nelisp-net--get proc :code) 0)
        "deleted\n"
      "connection broken by remote peer\n"))
   ((eq (aref proc 2) 'failed)
    (format "failed with code %s\n" (nelisp-net--get proc :code)))
   ((eq (aref proc 2) 'open) "run")
   (t (symbol-name (aref proc 2)))))

(defun nelisp-net--report-error (kind err)
  (if (and (boundp 'debug-on-error) debug-on-error)
      (signal (car err) (cdr err))
    (message "error in process %s: %s" kind (error-message-string err))))

(defun nelisp-net--insert (proc text)
  "Insert TEXT at the output marker of PROC, moving the marker."
  (let ((buffer (nelisp-net--get proc :buffer)))
    (when (and buffer (buffer-live-p buffer))
      (with-current-buffer buffer
        (let ((mark (nelisp-net--get proc :mark))
              (inhibit-read-only t))
          (unless (and mark (marker-buffer mark))
            (setq mark (nelisp-net--attach-mark proc buffer)))
          (save-excursion
            (save-restriction
              (widen)
              (goto-char mark)
              (insert-before-markers text)
              (set-marker mark (point)))))))))

(defun nelisp-net--deliver (proc text)
  "Hand TEXT to the filter of PROC."
  (let ((filter (nelisp-net--get proc :filter)))
    (cond
     ((or (null filter) (eq filter 'internal-default-process-filter))
      (nelisp-net--insert proc text))
     ((eq filter t) nil)
     (t (condition-case err
            (save-current-buffer
              (save-match-data (funcall filter proc text)))
          (error (nelisp-net--report-error "filter" err)))))))

(defun nelisp-net--default-sentinel (proc message)
  (let ((buffer (nelisp-net--get proc :buffer)))
    (when (and (not (eq (aref proc 2) 'open)) buffer (buffer-live-p buffer))
      (nelisp-net--insert
       proc (concat "\nProcess " (aref proc 1) " " message)))))

(defun nelisp-net--notify (proc message)
  "Run the sentinel of PROC with MESSAGE."
  (let ((sentinel (nelisp-net--get proc :sentinel)))
    (condition-case err
        (save-current-buffer
          (save-match-data
            (if (or (null sentinel)
                    (eq sentinel 'internal-default-process-sentinel))
                (nelisp-net--default-sentinel proc message)
              (funcall sentinel proc message))))
      (error (nelisp-net--report-error "sentinel" err)))))

;;; Decoding

(defun nelisp-net--raw-text-p (coding)
  "Return non-nil if CODING is one of the raw-text coding systems."
  (and coding (string-match-p "\\`raw-text" (symbol-name coding))))

(defun nelisp-net--detect-eol (proc coding bytes)
  "Fix the end-of-line type of PROC's coding systems from the first BYTES.
GNU's `read_process_output' records the type it detected for a decoding
system that left it open; the encoding system then defaults to Unix."
  (if (or (not (fboundp 'coding-system-eol-type))
          (not (vectorp (coding-system-eol-type coding)))
          (not (string-match-p "\n" bytes)))
      coding
    (let ((found (coding-system-change-eol-conversion
                  coding (if (string-match-p "\r\n" bytes) 'dos 'unix)))
          (encoding (nelisp-net--get proc :encoding)))
      (nelisp-net--set proc :decoding found)
      (when (and encoding (vectorp (coding-system-eol-type encoding)))
        (nelisp-net--set proc :encoding (coding-system-change-eol-conversion
                                         encoding 'unix)))
      found)))

(defun nelisp-net--incomplete-utf-8 (bytes)
  "Return how many bytes at the end of BYTES start an unfinished character."
  (let* ((n (length bytes)) (i (1- n)) (back 1) (result 0))
    (while (and (>= i 0) (<= back 4))
      (let ((b (aref bytes i)))
        (cond
         ((< b #x80) (setq back 5))
         ((< b #xc0) (setq i (1- i) back (1+ back)))
         (t (let ((need (cond ((>= b #xf0) 4) ((>= b #xe0) 3) (t 2))))
              (when (< back need) (setq result back))
              (setq back 5))))))
    result))

(defun nelisp-net--decode (proc bytes last)
  "Decode BYTES read from PROC; keep an unfinished tail unless LAST."
  (let* ((coding (nelisp-net--get proc :decoding))
         (carry (nelisp-net--get proc :carry)))
    (when carry
      (setq bytes (concat carry bytes))
      (nelisp-net--set proc :carry nil))
    (cond
     ((memq coding '(nil binary no-conversion no-conversion-unix)) bytes)
     ((nelisp-net--raw-text-p coding)
      ;; No character conversion, which the runtime's decoder lacks for
      ;; raw-text; only the line ends.
      (if (not (string-match-p "-dos\\'" (symbol-name coding)))
          bytes
        (when (and (not last) (> (length bytes) 0)
                   (eq (aref bytes (1- (length bytes))) ?\r))
          (nelisp-net--set proc :carry (substring bytes -1))
          (setq bytes (substring bytes 0 -1)))
        (replace-regexp-in-string "\r\n" "\n" bytes t t)))
     (t
      (unless last
        (let ((name (symbol-name coding))
              (keep 0))
          (when (or (string-match-p "utf-8" name)
                    (string-match-p "undecided" name))
            (setq keep (nelisp-net--incomplete-utf-8 bytes)))
          (when (and (= keep 0) (> (length bytes) 0)
                     (string-match-p "-dos\\'" name)
                     (eq (aref bytes (1- (length bytes))) ?\r))
            (setq keep 1))
          (when (> keep 0)
            (nelisp-net--set proc :carry (substring bytes (- keep)))
            (setq bytes (substring bytes 0 (- keep))))))
      ;; A filter gets multibyte text even when it is ASCII.
      (prog1 (string-to-multibyte (decode-coding-string bytes coding t))
        (setq last-coding-system-used
              (nelisp-net--detect-eol proc coding bytes)))))))

(defun nelisp-net--receive (fd &optional limit)
  "Read once from FD, at most LIMIT bytes.
Return a unibyte string, or the negated errno."
  (nelisp-net--with-memory (buffer nelisp-net--chunk)
    (let ((n (nelisp-net--os
              "recv" fd buffer
              (min nelisp-net--chunk
                   (if (and (null limit) (boundp 'read-process-output-max)
                            (integerp read-process-output-max))
                       (max 1 read-process-output-max)
                     (or limit nelisp-net--chunk))))))
      (if (< n 0) n (ptr-read-bytes buffer n)))))

(defun nelisp-net-descriptor (proc)
  "Return the descriptor of the network process PROC, -1 when it has none."
  (aref proc 3))

(defun nelisp-net-nowait-p (proc)
  "Return non-nil if PROC was made with `:nowait'."
  (and (plist-get (nelisp-net--get proc :contact) :nowait) t))

(defun nelisp-net-set-transport (proc transport)
  "Make all data of PROC pass through TRANSPORT, a cons (READ . WRITE).
READ takes the most bytes wanted, and returns a unibyte string, \"\" at the
end of the stream or nil when nothing is there.  WRITE takes a unibyte
string and a start, and returns the number of bytes taken.  An error of
either ends the connection; nothing goes round TRANSPORT."
  (nelisp-net--set proc :transport transport))

(defun nelisp-net-pending-p (proc)
  "Return non-nil if PROC has data that its descriptor does not show."
  (and (nelisp-net--get proc :transport)
       (eq (aref proc 2) 'open)
       (fboundp 'emacs-tls-ffi-pending)
       (> (emacs-tls-ffi-pending proc) 0)))

(defun nelisp-net--input (proc)
  "Read once from PROC.  Return a unibyte string or the negated errno."
  (let ((transport (nelisp-net--get proc :transport)))
    (if (null transport)
        (nelisp-net--receive (aref proc 3))
      (condition-case nil
          (or (funcall (car transport)
                       (if (and (boundp 'read-process-output-max)
                                (integerp read-process-output-max))
                           (max 1 (min nelisp-net--chunk
                                       read-process-output-max))
                         nelisp-net--chunk))
              -11)
        (error "")))))

(defun nelisp-net--receive-datagram (proc)
  "Read one datagram from PROC, keeping the address it came from."
  (let* ((address (nelisp-net--get proc :datagram))
         (n (length address))
         (limit (if (and (boundp 'read-process-output-max)
                         (integerp read-process-output-max))
                    (max 1 (min nelisp-net--chunk read-process-output-max))
                  nelisp-net--chunk)))
    (nelisp-net--with-memory (buffer nelisp-net--chunk)
      (nelisp-net--with-memory (p 136)
        ;; A sender without an address leaves the old one, as in GNU.
        (nelisp-net--write-octets p address)
        (ptr-write-u32 p 128 n)
        (let ((got (nelisp-net--os "recvfr" (aref proc 3) buffer limit
                                   p (+ p 128))))
          (if (< got 0)
              got
            (nelisp-net--set proc :datagram (nelisp-net--read-octets p n))
            (ptr-read-bytes buffer got)))))))

(defconst nelisp-net--collect-first (* 24 1024 1024)
  "Bytes received on a connection before the first extra garbage collection.
A large body leaves dead read strings and dead buffer text behind, one copy
per growth of the buffer, and the collector's own budget lets them pile up.
Collecting each time the received total doubles keeps the peak near half
for a fixed share of the time.")

(defun nelisp-net--received (proc count)
  "Note COUNT more bytes received on PROC; collect at each doubling."
  (let ((total (+ count (or (nelisp-net--get proc :received) 0))))
    (nelisp-net--set proc :received total)
    (when (>= total (or (nelisp-net--get proc :collect-at)
                        nelisp-net--collect-first))
      (nelisp-net--set proc :collect-at (* 2 total))
      (garbage-collect))))

(defun nelisp-net--read (proc)
  "Read once from PROC.  Return t if output was delivered, `eof' at the end."
  (let ((bytes (if (= (nelisp-net--socktype proc) 2)
                   (nelisp-net--receive-datagram proc)
                 (nelisp-net--input proc))))
    (cond
     ((and (stringp bytes) (> (length bytes) 0))
      (let ((count (length bytes))
            (text (nelisp-net--decode proc bytes nil)))
        (when (> (length text) 0)
          (nelisp-net--deliver proc text)
          (nelisp-net--received proc count)
          t)))
     ;; EAGAIN, EINTR
     ((memql bytes '(-11 -4)) nil)
     ;; An empty datagram is not the end of anything.
     ((and (equal bytes "") (= (nelisp-net--socktype proc) 2)) nil)
     (t 'eof))))

(defun nelisp-net--peer-closed (proc)
  "Handle the end of the connection of PROC, as GNU's `status_notify'."
  (when (nelisp-net--get proc :carry)
    (let ((text (nelisp-net--decode proc "" t)))
      (when (> (length text) 0) (nelisp-net--deliver proc text))))
  (when (memq (aref proc 2) '(open listen))
    (aset proc 2 'closed)
    (nelisp-net--set proc :code 256)
    (nelisp-net--deactivate proc)
    (when (or (not (boundp 'delete-exited-processes)) delete-exited-processes)
      (nelisp-net--unregister proc))
    (nelisp-net--notify proc "connection broken by remote peer\n")))

;;; Event dispatch

(defun nelisp-net--accept (server)
  "Accept one pending connection on SERVER."
  (let (fd peer)
    (nelisp-net--with-memory (p 136)
      (ptr-write-u32 p 128 128)
      (setq fd (nelisp-net--os "accept" (aref server 3) p (+ p 128)
                               (logior 524288 2048)))
      (when (>= fd 0)
        (setq peer (nelisp-net--sockaddr-to-lisp
                    (nelisp-net--read-octets
                     p (min 128 (ptr-read-u32 p 128)))))))
    (if (< fd 0)
        (when (and (/= fd -11) (nelisp-net--get server :log))
          (funcall (nelisp-net--get server :log) server nil
                   (concat "accept failed with code" (number-to-string (- fd))
                           "\n")))
      (setq nelisp-net--connect-counter (1+ nelisp-net--connect-counter))
      (let* ((host t) (service nil) (suffix nil) (buffer nil)
             (filter (nelisp-net--get server :filter))
             (contact (copy-sequence (nelisp-net--get server :contact))))
        (cond
         ((and (vectorp peer) (= (length peer) 5))
          (setq host (format "%d.%d.%d.%d" (aref peer 0) (aref peer 1)
                             (aref peer 2) (aref peer 3))
                service (aref peer 4)
                suffix (format " <%s:%d>" host service)))
         ((and (vectorp peer) (= (length peer) 9))
          (setq host (mapconcat (lambda (i) (format "%x" (aref peer i)))
                                '(0 1 2 3 4 5 6 7) ":")
                service (aref peer 8)
                suffix (format " <[%s]:%d>" host service)))
         (t (setq suffix (format " <%d>" nelisp-net--connect-counter))))
        (when (or (null filter) (eq filter 'internal-default-process-filter)
                  (eq filter t))
          (let ((sbuf (nelisp-net--get server :buffer)))
            (setq buffer (get-buffer-create
                          (concat (if sbuf (buffer-name sbuf) (aref server 1))
                                  suffix)))))
        (setq contact (plist-put contact :server nil))
        (setq contact (plist-put contact :host host))
        (when service (setq contact (plist-put contact :service service)))
        (setq contact (plist-put contact :remote peer))
        (let ((local (nelisp-net--name-of fd "lname")))
          (when local (setq contact (plist-put contact :local local))))
        (let ((child (nelisp-net--new (concat (aref server 1) suffix)
                                      contact)))
          (nelisp-net--own fd)
          (aset child 2 'open)
          (aset child 3 fd)
          (nelisp-net--set child :plist
                           (copy-sequence (nelisp-net--get server :plist)))
          (nelisp-net--set child :socktype (nelisp-net--socktype server))
          (nelisp-net--set child :buffer buffer)
          (nelisp-net--set child :filter filter)
          (nelisp-net--set child :sentinel (nelisp-net--get server :sentinel))
          (nelisp-net--set child :decoding (nelisp-net--get server :decoding))
          (nelisp-net--set child :encoding (nelisp-net--get server :encoding))
          (nelisp-net--attach-mark child buffer)
          (nelisp-net--register child)
          (let ((from (if (stringp host) host "-"))
                (log (nelisp-net--get server :log)))
            (when log
              (condition-case err
                  (funcall log server child (concat "accept from " from "\n"))
                (error (nelisp-net--report-error "log" err))))
            (nelisp-net--notify child (concat "open from " from "\n"))))))))

(defun nelisp-net--finish-connect (proc)
  "Complete or fail the non-blocking connect of PROC."
  (let ((errno (nelisp-net--socket-error (aref proc 3))))
    (if (= errno 0)
        (if (memq (nelisp-net--get proc :tls) '(t busy))
            (nelisp-net--continue-tls proc)
          (nelisp-net--set proc :tls nil)
          (aset proc 2 'open)
          (nelisp-net--notify proc "open\n"))
      (let ((pending (nelisp-net--get proc :pending)))
        (nelisp-net--deactivate proc)
        (if pending
            (progn
              (nelisp-net--set proc :pending nil)
              (nelisp-net--open-socket proc pending nil t 5)
              (when (eq (aref proc 2) 'connect)
                (setq nelisp-process-adapter--live
                      (cons proc nelisp-process-adapter--live))))
          (aset proc 2 'failed)
          (nelisp-net--set proc :code errno)
          (nelisp-net--notify proc (format "failed with code %d\n" errno)))))))

(defun nelisp-net--fail (proc reason)
  "Close PROC with the status (failed REASON).
GNU does this without telling the sentinel."
  (nelisp-net--deactivate proc)
  (nelisp-net--set proc :code reason)
  (aset proc 2 'failed))

(defun nelisp-net--continue-tls (proc &optional later)
  "Start or continue the TLS handshake of the connected client PROC.
If LATER, the next wait announces a finished one, not this call."
  ;; The Network Security Manager may wait for an answer, and so come here
  ;; again.
  (unless (eq (nelisp-net--get proc :tls) 'busy)
    (nelisp-net--set proc :tls 'busy)
    (let ((result (unwind-protect (emacs-tls-ffi-continue proc)
                    (nelisp-net--set proc :tls t))))
      (cond
       ;; nsm.el deletes a process it refuses; the reason comes on top.
       ((consp result) (nelisp-net--fail proc (car (cdr result))))
       ((not (eq (aref proc 2) 'connect)) nil)
       ((not (eq result 'connected)) nil)
       (later (nelisp-net--set proc :tls 'done))
       (t (nelisp-net--set proc :tls nil)
          (aset proc 2 'open)
          (nelisp-net--notify proc "open\n"))))))

(defun nelisp-net--start-tls (proc parameters)
  "Begin TLS on the new client PROC with PARAMETERS, as GNU does.
PARAMETERS is the value of `:tls-parameters'."
  (unless (fboundp 'gnutls-asynchronous-parameters)
    (nelisp-net--delete proc)
    (error "GnuTLS not available"))
  (gnutls-asynchronous-parameters proc parameters)
  (cond
   ((eq (aref proc 2) 'connect)
    (nelisp-net--set proc :tls t)
    (when (and (>= (aref proc 3) 0)
               (/= (nelisp-net--poll (aref proc 3) 4) 0)
               (= (nelisp-net--socket-error (aref proc 3)) 0))
      ;; The caller has not had the chance to set a sentinel.
      (nelisp-net--continue-tls proc t)))
   ((eq (aref proc 2) 'open)
    (let ((result (condition-case err (emacs-tls-ffi-continue proc)
                    (error (nelisp-net--deactivate proc)
                           (aset proc 2 'closed)
                           (nelisp-net--unregister proc)
                           (signal (car err) (cdr err))))))
      (cond ((eq result 'connected) (nelisp-net--notify proc "open\n"))
            ;; GNU leaves a process whose handshake failed open.  Here its
            ;; transport ends the stream at the first use.
            ((and (consp result) (not (eql (gnutls-get-initstage proc) 8)))
             (nelisp-net--fail proc (car (cdr result)))))))))

(defun nelisp-net--service (proc)
  "Handle whatever is pending on PROC.  Return t if output was delivered."
  (let ((status (aref proc 2)) (fd (aref proc 3)))
    (cond
     ((nelisp-net--get proc :lookup) (nelisp-net--check-lookup proc) nil)
     ((or (< fd 0) (nelisp-net--get proc :stopped)) nil)
     ((eq status 'open)
      (and (not (eq (nelisp-net--get proc :filter) t))
           (or (nelisp-net-pending-p proc)
               (/= (nelisp-net--poll fd 1) 0))
           (let ((r (nelisp-net--read proc)))
             (if (eq r 'eof)
                 (progn (nelisp-net--peer-closed proc) nil)
               r))))
     ((eq status 'connect)
      (when (if (and (memq (nelisp-net--get proc :tls) '(t busy))
                     (nelisp-net--get proc :transport))
                ;; A handshake that waits for the peer leaves the socket
                ;; writable.  Give the answer a moment, so that the count of
                ;; tries stays a measure of time.
                (progn (nelisp-net--poll fd 1 5) t)
              (/= (nelisp-net--poll fd 4) 0))
        (nelisp-net--finish-connect proc))
      nil)
     ((eq status 'listen)
      (when (and (not (eq (nelisp-net--get proc :filter) t))
                 (/= (nelisp-net--poll fd 1) 0))
        (nelisp-net--accept proc))
      nil)
     (t nil))))

;;; Sending, closing and deleting

(defun nelisp-net--wait-connecting (proc)
  (while (eq (aref proc 2) 'connect)
    (nelisp-process-adapter--wait nil 0 20 nil)))

(defun nelisp-net--require-running (proc)
  (nelisp-net--wait-connecting proc)
  (unless (eq (nelisp-net--status proc) 'open)
    (error "Process %s not running: %s" (aref proc 1)
           (nelisp-net--status-message proc))))

(defun nelisp-net--transmit (fd bytes)
  "Write the unibyte string BYTES to FD.
Return the number of bytes taken, or the negated errno."
  (let ((n (length bytes)))
    (nelisp-net--with-memory (p (1+ n))
      (ptr-write-bytes p bytes)
      (nelisp-net--os "send" fd p n))))

(defun nelisp-net--output (proc bytes)
  "Offer BYTES to PROC; return the number taken or the negated errno."
  (let ((transport (nelisp-net--get proc :transport)))
    (if (null transport)
        (nelisp-net--transmit (aref proc 3) bytes)
      (condition-case nil
          (let ((n (funcall (cdr transport) bytes 0)))
            (if (and (integerp n) (> n 0)) n -11))
        (error -32)))))

(defun nelisp-net--send (proc string)
  (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
  (nelisp-net--require-running proc)
  (unless (nelisp-net--get proc :eof)
    (let* ((coding (nelisp-net--get proc :encoding))
           (bytes (cond
                   ((nelisp-net--raw-text-p coding)
                    (let ((octets (if (multibyte-string-p string)
                                      (encode-coding-string string 'utf-8-unix t)
                                    string)))
                      (if (string-match-p "-dos\\'" (symbol-name coding))
                          (replace-regexp-in-string "\n" "\r\n" octets t t)
                        octets)))
                   ((memq coding '(nil binary no-conversion))
                    ;; No conversion keeps the internal (UTF-8) bytes.
                    (if (multibyte-string-p string)
                        (encode-coding-string string 'utf-8-unix t)
                      string))
                   ((or (multibyte-string-p string)
                        (not (string-match-p "-unix\\'\\|^raw-text\\'"
                                             (symbol-name coding))))
                    (encode-coding-string string coding t))
                   (t string)))
           (bytes (if (multibyte-string-p bytes) 
                        (encode-coding-string bytes 'utf-8-unix t)
                    bytes)))
      (when coding (setq last-coding-system-used coding))
      (cond
       ((= (length bytes) 0) nil)
       ((/= (nelisp-net--socktype proc) 1) (nelisp-net--send-packet proc bytes))
       (t (nelisp-net--set proc :queue
                           (nconc (nelisp-net--get proc :queue)
                                  (list (cons bytes 0))))
          (nelisp-net--flush proc))))))

(defun nelisp-net--transmit-packet (proc bytes)
  "Send BYTES as one packet of PROC; return the count or the negated errno."
  (let ((n (length bytes))
        (address (nelisp-net--get proc :datagram)))
    (nelisp-net--with-buffer (p (1+ n))
      (ptr-write-bytes p bytes)
      (if (not address)
          (nelisp-net--os "send" (aref proc 3) p n)
        (nelisp-net--with-memory (a 136)
          (nelisp-net--write-octets a address)
          (nelisp-net--os "sendto" (aref proc 3) p n a (length address)))))))

(defun nelisp-net--send-packet (proc bytes)
  "Send BYTES from the datagram or seqpacket PROC, whole."
  (let (n)
    (while (memql (setq n (nelisp-net--transmit-packet proc bytes)) '(-11 -4))
      (nelisp-process-adapter--wait nil 0 1 nil))
    (cond
     ((>= n 0) nil)
     ((= n -32)
      (aset proc 2 'closed)
      (nelisp-net--set proc :code 256)
      (nelisp-net--deactivate proc)
      (error "Process %s no longer connected to pipe; closed it" (aref proc 1)))
     (t (nelisp-net--signal-errno (if (and (= n -90)
                                           (nelisp-net--get proc :datagram))
                                      "Sending datagram"
                                    "Writing to process")
                                  (- n) (list proc))))))

(defun nelisp-net--flush (proc)
  "Write everything queued for PROC.
A filter that runs meanwhile may send too; its text follows ours."
  (let (entry)
    (while (and (setq entry (car (nelisp-net--get proc :queue)))
                (eq (aref proc 2) 'open))
      (let* ((bytes (car entry))
             (start (cdr entry))
             (n (nelisp-net--output
                 proc
                 (if (and (= start 0) (<= (length bytes) nelisp-net--chunk))
                     bytes
                   (substring bytes start
                              (min (length bytes)
                                   (+ start nelisp-net--chunk)))))))
        (cond
         ((>= n 0)
          (setcdr entry (+ start n))
          (when (>= (+ start n) (length bytes))
            (nelisp-net--set proc :queue
                             (cdr (nelisp-net--get proc :queue)))))
         ((or (= n -11) (= n -4))
          ;; The peer may be served by this very process.
          (nelisp-process-adapter--wait nil 0 1 nil))
         ((= n -32)
          (nelisp-net--set proc :queue nil)
          (aset proc 2 'closed)
          (nelisp-net--set proc :code 256)
          (nelisp-net--deactivate proc)
          (error "Process %s no longer connected to pipe; closed it"
                 (aref proc 1)))
         (t (nelisp-net--set proc :queue nil)
            (nelisp-net--signal-errno "Writing to process" (- n)
                                      (list proc))))))))

(defun nelisp-net--send-eof (proc)
  (unless (nelisp-net--get proc :datagram)
    (nelisp-net--require-running proc)
    (nelisp-net--os "shut" (aref proc 3) 1)
    (nelisp-net--set proc :eof t))
  proc)

(defun nelisp-net--delete (proc)
  (let ((listed (memq proc nelisp-net--processes)))
    (nelisp-net--deactivate proc)
    (nelisp-net--set proc :stopped nil)
    (aset proc 2 'closed)
    (nelisp-net--set proc :code 0)
    (nelisp-net--unregister proc)
    (when listed (nelisp-net--notify proc "deleted\n")))
  nil)

;;; Hooks for the command loop's wait

(defun nelisp-net-live-processes ()
  "Return the network processes a wait can service, in descriptor order."
  (let ((out nil))
    (dolist (p nelisp-process-adapter--live)
      (when (and (nelisp--network-process-p p) (nelisp-net-source-p p))
        (setq out (cons p out))))
    (sort out (lambda (a b) (< (aref a 3) (aref b 3))))))

(defun nelisp-net-dispatch (&optional process just-this-one)
  "Service the network connections without waiting.
Return non-nil if PROCESS (or, when nil, any connection) delivered output."
  (let ((any nil))
    (unless (and process just-this-one (not (nelisp--network-process-p process)))
      (dolist (p (if (and process just-this-one)
                     (list process)
                   (nelisp-net-live-processes)))
        (when (and (nelisp-net--service p)
                   (or (null process) (eq p process)))
          (setq any t))))
    any))

(defun nelisp-net-wait-events (process)
  "Return the poll(2) events that a wait on PROCESS needs, 0 for none."
  (cond ((< (aref process 3) 0) 0)
        ((and (eq (aref process 2) 'connect)
              (or (null (nelisp-net--get process :transport))
                  (not (memq (nelisp-net--get process :tls) '(t busy)))))
         4)
        ((nelisp-net--get process :stopped) 0)
        ((nelisp-net-reading-p process) 1)
        (t 0)))

(defun nelisp-net-reading-p (process)
  "Return non-nil unless the network PROCESS has its input stopped by filter t."
  (not (eq (nelisp-net--get process :filter) t)))

(defun nelisp-net-source-p (process)
  "Return non-nil while the network PROCESS can produce output or status."
  (or (>= (aref process 3) 0) (nelisp-net-lookup-p process)))

(defun nelisp-net-lookup-p (process)
  "Return non-nil while a name lookup of the network PROCESS is under way.
No descriptor shows its end, so a wait must look again soon."
  (and (nelisp-net--get process :lookup) t))

;;; The public process functions, on network processes

(defun nelisp-net--op (name args)
  "Apply the public process function NAME to ARGS, whose first is a process."
  (let ((proc (car args))
        (a (car (cdr args)))
        (b (car (cdr (cdr args)))))
    (cond
     ((eq name 'processp) t)
     ((eq name 'process-status) (nelisp-net--status proc))
     ((eq name 'process-name) (aref proc 1))
     ((eq name 'process-type) 'network)
     ((memq name '(process-id process-tty-name process-running-child-p)) nil)
     ((eq name 'process-command) (and (nelisp-net--get proc :stopped) t))
     ((eq name 'process-exit-status) (or (nelisp-net--get proc :code) 0))
     ((eq name 'process-live-p)
      (memq (nelisp-net--status proc) '(run open listen connect stop)))
     ((eq name 'process-buffer) (nelisp-net--get proc :buffer))
     ((eq name 'set-process-buffer)
      (unless (or (null a) (bufferp a))
        (signal 'wrong-type-argument (list 'bufferp a)))
      (unless (eq a (nelisp-net--get proc :buffer))
        (nelisp-net--set proc :buffer a)
        (nelisp-net--attach-mark proc a))
      (nelisp-net--set proc :contact
                       (plist-put (nelisp-net--get proc :contact) :buffer a))
      a)
     ((eq name 'process-mark)
      (or (nelisp-net--get proc :mark)
          (nelisp-net--attach-mark proc (nelisp-net--get proc :buffer))))
     ((eq name 'process-filter)
      (or (nelisp-net--get proc :filter) 'internal-default-process-filter))
     ((eq name 'set-process-filter)
      (nelisp-net--set proc :filter a)
      a)
     ((eq name 'process-sentinel)
      (or (nelisp-net--get proc :sentinel) 'internal-default-process-sentinel))
     ((eq name 'set-process-sentinel)
      (nelisp-net--set proc :sentinel a)
      (or a 'internal-default-process-sentinel))
     ((eq name 'process-contact)
      ;; While the name is looked up there is nothing to tell; B is NO-BLOCK.
      (if (and b (nelisp-net--get proc :lookup))
          nil
        (nelisp-net--wait-lookup proc)
        (let ((contact (nelisp-net--get proc :contact)))
          (when (and (nelisp-net--get proc :datagram) (>= (aref proc 3) 0)
                     (memq a '(t :remote)))
            (setq contact (plist-put contact :remote
                                     (nelisp-net--sockaddr-to-lisp
                                      (nelisp-net--get proc :datagram)))))
          (cond ((null a) (list (plist-get contact :host)
                                (plist-get contact :service)))
                ((eq a t) contact)
                (t (plist-get contact a))))))
     ((memq name '(process-datagram-address set-process-datagram-address))
      (nelisp-net--wait-lookup proc)
      (let ((address (and (>= (aref proc 3) 0)
                          (nelisp-net--get proc :datagram))))
        (cond
         ((not address) nil)
         ((eq name 'process-datagram-address)
          (nelisp-net--sockaddr-to-lisp address))
         (t (let ((sa (nelisp-net--lisp-to-sockaddr a)))
              (when (and sa (= (length (cdr sa)) (length address)))
                (nelisp-net--set proc :datagram (cdr sa))
                a))))))
     ((eq name 'process-plist) (nelisp-net--get proc :plist))
     ((eq name 'set-process-plist)
      (unless (listp a) (signal 'wrong-type-argument (list 'listp a)))
      (nelisp-net--set proc :plist a))
     ((eq name 'process-get)
      ;; The connection's own settings stay reachable by their keyword.
      (if (memq a nelisp-net--keys)
          (nelisp-net--get proc a)
        (plist-get (nelisp-net--get proc :plist) a)))
     ((eq name 'process-put)
      (if (memq a nelisp-net--keys)
          (nelisp-net--set proc a b)
        (nelisp-net--set proc :plist
                         (plist-put (nelisp-net--get proc :plist) a b))
        b))
     ((eq name 'process-query-on-exit-flag)
      (not (nelisp-net--get proc :noquery)))
     ((eq name 'set-process-query-on-exit-flag)
      (nelisp-net--set proc :noquery (not a))
      a)
     ((eq name 'process-coding-system)
      (cons (nelisp-net--get proc :decoding) (nelisp-net--get proc :encoding)))
     ((eq name 'set-process-coding-system)
      ;; A plain start has no coding-system table to check against.
      (when (fboundp 'check-coding-system)
        (when a (check-coding-system a))
        (when b (check-coding-system b)))
      (nelisp-net--set proc :decoding a)
      (nelisp-net--set proc :encoding b)
      nil)
     ((eq name 'process-send-string) (nelisp-net--send proc a) nil)
     ((eq name 'process-send-region)
      (nelisp-net--send proc (buffer-substring-no-properties a b))
      nil)
     ((eq name 'process-send-eof) (nelisp-net--send-eof proc))
     ((eq name 'delete-process) (nelisp-net--delete proc))
     ((eq name 'stop-process)
      (nelisp-net--set proc :stopped t)
      proc)
     ((eq name 'continue-process)
      (nelisp-net--set proc :stopped nil)
      proc)
     (t (signal 'wrong-type-argument (list 'processp proc))))))

(when (fboundp 'nl-ffi-call)
  (defun make-network-process (&rest args)
    "Create and return a network server or client process (GNU process.c)."
    (nelisp-net--make args))
  (defvar nelisp-net--process-contact-base
    (and (fboundp 'process-contact) (symbol-function 'process-contact))
    "The `process-contact' for processes that are not network processes.")
  (defun process-contact (process &optional key no-block)
    "Return the contact information of PROCESS."
    (cond ((nelisp--network-process-p process)
           (nelisp-net--op 'process-contact (list process key)))
          ;; A subprocess answers t to any key (GNU process.c).
          ((and (processp process)
                (not (and (vectorp process)
                          (eq (aref process 0) 'pipe-process))))
           t)
          (nelisp-net--process-contact-base
           (funcall nelisp-net--process-contact-base process key no-block))
          (t (signal 'wrong-type-argument (list 'processp process))))))

(defun nelisp--make-network-process-object (name status fd)
  (vector 'network-process name status fd nil))

(defun nelisp--network-process-p (object)
  (and (vectorp object) (> (length object) 0)
       (eq (aref object 0) 'network-process)))

(defun nelisp-process-adapter--subprocess-not-running-error (process)
  "Signal the `error' real Emacs signals from `process-send-string'/
`process-send-eof' on a subprocess PROCESS that is not running:
\"Process NAME not running: STATUS\", STATUS the exact sentinel-shaped
status string (trailing newline embedded, not stripped) -- measured
directly against host Emacs 31.1 for both a `delete-process'-killed
child (\"Process cat2 not running: killed\\n\") and one that had
already exited on its own (\"Process cat2c not running: finished\\n\").
Reuses `nelisp-process-adapter--sentinel-message' (above) for STATUS."
  (signal 'error
          (list (format "Process %s not running: %s"
                        (nelisp-process-adapter--name process)
                        (nelisp-process-adapter--sentinel-message process)))))

(defun process-send-string (process string)
  "Doc 194 P0 (`network-process') + this phase's subprocess extension:
send STRING's raw bytes to PROCESS.

`network-process' (Doc 194 P0, UNCHANGED by this phase): via
`nelisp-socket-send' -- byte-clean, UTF-8 multibyte content included,
no decode/re-encode pass.

A native subprocess (`nelisp-process-object-p', Doc 184 shape -- THIS
phase's addition): via the native `nelisp-process-write' builtin (Doc
184 S1.1, dispatch-table entry `(:lit \"nelisp-process-write\")'),
which writes to the child's stdin pipe -- already exercised directly,
unwrapped, by `make standalone-reader-process-adapter-smoke''s own
filter fixture (Makefile).  That pipe is opened BLOCKING on this
runtime (`nl_bi_process_start_process' only ever calls `nl_os_process_
set_nonblock' on the READ side, never the stdin write side backing
this call), so one `nelisp-process-write' call is a synchronous,
whole-string write for any string that fits in a single write(2) --
matching real Emacs's own synchronous `process-send-string' contract
for a pipe-connected subprocess with no explicit output flow control
(measured against host Emacs 31.1: \"hello\\n\" is observed by the
peer's filter before the following `accept-process-output' call even
returns).  A truly oversized write that the kernel itself splits across
multiple `write(2)' calls is NOT chunked/retried here -- no caller in
this codebase depends on that, and this is the one place such a retry
loop would need to be added later.  Signals the `error' shape
`nelisp-process-adapter--subprocess-not-running-error' documents for a
PROCESS that is not live, or whose write failed for any other reason
(`nelisp-process-write' returning nil -- EPIPE et al.).

Anything that is neither shape signals `wrong-type-argument' against
`processp' -- Doc 194's original scoping signalled against the
internal `nelisp--network-process-p' predicate instead; this phase
widens the check to also accept the native shape, so the generic \"not
a process at all\" case now matches real Emacs's own vocabulary
(measured directly: `(wrong-type-argument processp 42)')."
  (cond
   ((nelisp-process-buffer-p process)
    (unless (process-live-p process)
      (nelisp-process-adapter--subprocess-not-running-error process))
    (unless (stringp string) (signal 'wrong-type-argument (list 'stringp string)))
    (aset process 5 (concat (aref process 5) string)))
   ((nelisp--network-process-p process)
    (nelisp-net--send process string))
   ((and (fboundp 'nelisp-process-object-p) (nelisp-process-object-p process))
    (unless (process-live-p process)
      (nelisp-process-adapter--subprocess-not-running-error process))
    (let ((n (nelisp-process-write process string)))
      (unless n
        (nelisp-process-adapter--subprocess-not-running-error process))))
   (t (signal 'wrong-type-argument (list 'processp process)))))

(defun process-send-eof (&optional process)
  "Doc 184 subprocess extension: close PROCESS's stdin write-end via the
native `nelisp-process-close-stdin' builtin (Doc 184 S1.1, dispatch-
table entry `(:lit \"nelisp-process-close-stdin\")'), so the child
observes EOF on its own standard input -- matching real Emacs's own
`process-send-eof' contract for a pipe-connected subprocess (measured
against host Emacs 31.1: returns the PROCESS object itself on success;
a SECOND call, made after the child has since exited, signals the exact
same \"Process NAME not running: STATUS\\n\" shape `process-send-string'
above signals, measured directly -- reused here via
`nelisp-process-adapter--subprocess-not-running-error').

PROCESS defaults to nil; unlike real Emacs (whose nil default is \"the
current buffer's process\"), this runtime does not model buffer/process
association at all (`process-contact' above documents the same gap),
so nil is a no-op here, matching `delete-process' just above's own
established convention for this file rather than inventing a new one.

A `network-process' EOF is a TCP half-close (`shutdown(2)' with
`SHUT_WR'); this runtime has no native half-close primitive yet --
`nelisp-socket-close' is a full close and using it here would also
silently drop this side's ability to keep reading, unlike Emacs's own
contract -- so a `network-process' argument signals `wrong-type-
argument' against `nelisp-process-object-p', the mirror image of
`process-send-string''s own original (pre-this-phase) subprocess
restriction."
  (cond
   ((null process) nil)
   ((nelisp-process-buffer-p process)
    (unless (process-live-p process)
      (nelisp-process-adapter--subprocess-not-running-error process))
    (nelisp-process-buffer-drain process)
    (aset process 2 'closed)
    process)
   ((and (fboundp 'nelisp-process-object-p) (nelisp-process-object-p process))
    (unless (process-live-p process)
      (nelisp-process-adapter--subprocess-not-running-error process))
    ;; A PTY child reads one terminal; its stdin cannot be closed
    ;; separately.  GNU sends the terminal's EOF character instead.
    (if (and (fboundp 'emacs-process--native-metadata)
             (emacs-process--native-metadata process :pty-master))
        (process-send-string process "\004")
      (nelisp-process-close-stdin process))
    process)
   ((nelisp--network-process-p process)
    (nelisp-net--send-eof process))
   (t (signal 'wrong-type-argument (list 'processp process)))))

(when (fboundp 'nl-ffi-call)
  (defun process-send-region (process start end)
  "Doc 184 subprocess extension (+ `network-process', via the same
`process-send-string' call below): send the current buffer's text
between START and END to PROCESS.  Built on `buffer-substring' (Doc 188
P2 -- already matches real Emacs's own START/END-either-order and
`args-out-of-range'/`wrong-type-argument' contract, measured there) and
`process-send-string' above, so both inherit their existing, separately
measured contracts for free rather than duplicating them.

Real Emacs documents sending a large region in several bunches,
interleaved with the process's own output; this runtime sends the
whole substring through one `process-send-string' call instead -- a
real narrowing versus that documented behavior, not hidden here. No
caller in this codebase depends on chunked delivery, and any future fix
for a truly large write belongs in `process-send-string' itself, the
one place both callers of it would then inherit it from."
  (process-send-string process (buffer-substring start end))))

;; `open-network-stream' is GNU's own, from lisp/net/network-stream.el.
;; `defalias', not `autoload': a runtime image built from an earlier
;; adapter already holds a definition under this name.
(when (and (fboundp 'nl-ffi-call) (not (featurep 'network-stream)))
  (defalias 'open-network-stream
    '(autoload "network-stream"
       "Open a TCP connection to HOST, maybe upgraded to TLS." nil nil)))

;; What process.c announces for `featurep'.
(when (fboundp 'nl-ffi-call)
  (dolist (feature `(,@(and (eq system-type 'gnu/linux) '((:type seqpacket)))
                     (:type datagram)
                     (:nowait t)
                     ,@(and (not (eq system-type 'windows-nt)) '((:family local)))
                     (:family ipv4) (:family ipv6)
                     (:service t) (:server t) :bindtodevice :broadcast
                     :dontroute :keepalive :linger :oobinline :priority
                     :reuseaddr :nodelay))
    (unless (member feature (get 'make-network-process 'subfeatures))
      (put 'make-network-process 'subfeatures
           (cons feature (get 'make-network-process 'subfeatures)))))
  (provide 'make-network-process))

;;; Installation over the layered process accessors

(defconst nelisp-net--public-names
  '(processp process-status process-name process-type process-id
    process-tty-name process-running-child-p process-command
    process-exit-status process-live-p process-buffer set-process-buffer
    process-mark process-filter set-process-filter process-sentinel
    set-process-sentinel process-contact process-plist set-process-plist
    process-get process-put process-query-on-exit-flag
    set-process-query-on-exit-flag process-coding-system
    set-process-coding-system process-send-string process-send-region
    process-datagram-address set-process-datagram-address
    process-send-eof delete-process stop-process continue-process)
  "Process functions that have their own arm for network processes.")

(defconst nelisp-net--designator-names
  '(process-status process-send-string process-send-region process-send-eof
    delete-process stop-process continue-process)
  "Functions whose argument may be a process name, a buffer or nil.")

(defun nelisp-net--find (designator)
  "Return the network process DESIGNATOR means, or nil."
  (cond
   ((nelisp--network-process-p designator) designator)
   ((null nelisp-net--processes) nil)
   ((stringp designator)
    (let ((tail nelisp-net--processes) (found nil))
      (while (and tail (not found))
        (when (equal (aref (car tail) 1) designator) (setq found (car tail)))
        (setq tail (cdr tail)))
      found))
   ((or (null designator) (bufferp designator))
    (let ((p (get-buffer-process (or designator (current-buffer)))))
      (and (nelisp--network-process-p p) p)))
   (t nil)))

(defun nelisp-net--designated (name designator)
  "Return the process DESIGNATOR means for the function NAME.
Signal what GNU's `get_process' does when there is none."
  (cond
   ((processp designator) designator)
   ((and (stringp designator) (eq name 'process-status))
    (get-process designator))
   (t
    (let ((object designator))
      (when (stringp object)
        (setq object (or (get-process object) (get-buffer object)
                         (error "Process %s does not exist" object))))
      (when (null object) (setq object (current-buffer)))
      (if (not (bufferp object))
          object
        (unless (buffer-name object)
          (error "Attempt to get process for a dead buffer"))
        (or (get-buffer-process object)
            (error "Buffer %s has no process" (buffer-name object))))))))

(defun nelisp-net--dispatch (name designator next args)
  "Call the public function NAME with ARGS, for a network process or NEXT.
DESIGNATOR says whether the first argument of NAME designates a process."
  (let* ((first (car args))
         (proc (if designator
                   (nelisp-net--find first)
                 (and (nelisp--network-process-p first) first))))
    ;; process.c checks STRING before it looks for the process.
    (when (and (eq name 'process-send-string) (= (length args) 2)
               (not (stringp (car (cdr args)))))
      (signal 'wrong-type-argument (list 'stringp (car (cdr args)))))
    ;; The bare reader has no `get-process'.  Only a name, a buffer or nil
    ;; stands for another object; `processp' is not asked about the rest,
    ;; since it is wrapped itself and this runs for every send and status.
    ;; With no argument the next layer signals the arity error.
    (when (and designator args (null proc) next
               (or (null first) (stringp first) (bufferp first))
               (fboundp 'get-process) (fboundp 'get-buffer-process))
      (setq args (cons (nelisp-net--designated name first) (cdr args))))
    (cond
     (proc (nelisp-net--op name (cons proc (cdr args))))
     ;; A name that no process has: the status is nil.
     ((and (eq name 'process-status) (equal args '(nil))) nil)
     (next (apply next args))
     (t (signal 'wrong-type-argument (list 'processp (car args)))))))

(defun nelisp-net--wrap (name)
  "Give the public function NAME an arm for network processes, once."
  (unless (and (get name 'nelisp-net--wrapper)
               (eq (get name 'nelisp-net--wrapper) (symbol-function name)))
    (let ((next (and (fboundp name) (symbol-function name)))
          (designator (memq name nelisp-net--designator-names))
          (arity (if (fboundp name) (func-arity name) '(0 . many)))
          (name name))
      (fset name
            (lambda (&rest args)
              ;; GNU has one subr here: its arity error names NAME, not a layer.
              (let ((count (length args)))
                (when (or (< count (car arity))
                          (and (integerp (cdr arity)) (> count (cdr arity))))
                  (signal 'wrong-number-of-arguments
                          (list (if (memq name '(process-live-p process-get process-put))
                                    arity  ; Lisp functions in GNU
                                  name)
                                count))))
              (nelisp-net--dispatch name designator next args)))
      (put name 'nelisp-net--wrapper (symbol-function name)))))

(defun nelisp-net-install-accessors ()
  "Route network processes through every public process function.
Call after the layers that define those functions are loaded."
  (when (fboundp 'nl-ffi-call)
    (dolist (name nelisp-net--public-names)
      (nelisp-net--wrap name))
    (unless (and (get 'process-list 'nelisp-net--wrapper)
                 (eq (get 'process-list 'nelisp-net--wrapper)
                     (symbol-function 'process-list)))
      (let ((next (and (fboundp 'process-list)
                       (symbol-function 'process-list))))
        (fset 'process-list
              (lambda ()
                (let ((rest (and next (funcall next)))
                      (net nelisp-net--processes))
                  (dolist (p net) (setq rest (delq p rest)))
                  (append net rest))))
        (put 'process-list 'nelisp-net--wrapper
             (symbol-function 'process-list))))))

(when (featurep 'emacs-cc-process-2)
  (nelisp-net-install-accessors))

(provide 'nelisp-process-adapter)
;;; nelisp-process-adapter.el ends here
