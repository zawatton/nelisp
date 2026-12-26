;;; emacs-process-events.el --- process objects + filter/sentinel for NeLisp -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Phase 7 — Layer 2 process-object port for NeLisp standalone.
;;
;; Builds on `emacs-network-ffi.el' (= libc socket FFI) to provide the
;; `make-network-process' + `process-*' surface that vendor `server.el'
;; / `jsonrpc.el' / anvil socket bridges expect.
;;
;; Process objects are vectors with a sentinel `:emacs-process-events'
;; head element so `processp' identifies them — Emacs's C process
;; objects are opaque so we cannot match them precisely, but the
;; surface (`set-process-filter' / `process-send-string' / etc) is
;; what consumers use.
;;
;;   [:emacs-process-events name fd kind status filter sentinel buffer
;;    plist coding-system child-of]
;;
;; - kind         = `network-server' / `network-connection' / `pipe'
;; - status       = `open' / `closed' / `connect' / `listen'
;; - child-of     = parent listener fd for accepted children, or nil
;;
;; Two registries:
;;   `emacs-process-events--by-fd'  hash fd → process (eventloop dispatch)
;;   `emacs-process-events--all'    list of all live processes
;;
;; Events delivery: `emacs-eventloop.el' loops on `poll(2)', and for
;; each ready fd looks up the process here, then dispatches:
;;   - listener fd ready → `accept', create child process, fire its
;;     sentinel with "open from server\n"
;;   - connection fd ready → `recv', fire filter with bytes (or fire
;;     sentinel with "connection broken by remote peer\n" on EOF).
;;
;; Each polyfill is gated on `unless (fboundp ...)' so under host Emacs
;; this file is a no-op.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- process filter/sentinel state lives in the nemacs event-loop bridge.
;;; Code:

(require 'emacs-process-coding)

(require 'emacs-network-ffi)


(defun emacs-process-events--signal-network-error (failure)
  "Signal a network FAILURE using GNU's server-bind error data.
The FFI adapter returns (:error STRING); preserve other diagnostics."
  (let ((diagnostic (cadr failure)) reason)
    (save-match-data
      (when (string-match "\\`bind(.*) failed: errno=\\([0-9]+\\)\\'" diagnostic)
        (setq reason
              (cdr (assq (string-to-number (match-string 1 diagnostic))
                         '((1 . "Operation not permitted")
                           (2 . "No such file or directory")
                           (13 . "Permission denied")
                           (20 . "Not a directory")
                           (22 . "Invalid argument")))))))
    (signal 'file-error (if reason (list "Cannot bind server socket" reason)
                         (list diagnostic)))))

;;;; --- registry ---------------------------------------------------------

(defvar emacs-process-events--by-fd (make-hash-table :test #'eql)
  "fd → process-vector lookup for the eventloop dispatcher.")

(defvar emacs-process-events--all nil
  "List of every live process-events vector.  Used by `process-list'.")

(defvar emacs-process-events--id-counter 0
  "Monotonic counter for `process-id'.  Process objects we create in
elisp do not have a kernel pid; we hand out ids from this counter.")


;;;; --- vector layout helpers --------------------------------------------

(defconst emacs-process-events--vec-tag :emacs-process-events
  "Sentinel value at index 0 to identify our process vectors.")

;; Index 0 = tag, 1 = name, 2 = fd, 3 = kind, 4 = status,
;; 5 = filter, 6 = sentinel, 7 = buffer, 8 = plist,
;; 9 = coding-system, 10 = child-of, 11 = id, 12 = recv-buffer,
;; 13 = on-exit-flag.

(defun emacs-process-events--make-vec (name fd kind status filter sentinel
                                            buffer plist coding child-of id)
  (vector emacs-process-events--vec-tag
          name fd kind status filter sentinel
          buffer plist coding child-of id "" t
          ;; 14 = `process-contact' plist of a TCP process.
          nil))

(defsubst emacs-process-events--processp (x)
  (and (vectorp x)
       (>= (length x) 14)
       (eq (aref x 0) emacs-process-events--vec-tag)))

(defun emacs-process-events--pipe-p (process)
  "Recognize the pipe connection representation supplied by the prelude."
  (and (vectorp process) (= (length process) 7)
       (eq (aref process 0) 'pipe-process)))

(defun emacs-process-events--require-process (process)
  "Validate a process owned by this provider."
  (unless (or (emacs-process-events--processp process)
              (emacs-process-events--pipe-p process))
    (signal 'wrong-type-argument (list 'processp process)))
  process)

(defun emacs-process-events--resolve-process (process)
  "Resolve a process object, process name, buffer, or current buffer."
  (if (stringp process)
      (or (get-process process)
          (error "Process %s does not exist" process))
    (emacs-process-builtins--resolve-process process)))

(defun emacs-process-events--get (proc idx)
  (emacs-process-events--require-process proc)
  (if (emacs-process-events--processp proc)
      (aref proc idx)
    ;; The prelude retains only name, status, fd, filter and output.
    ;; Slot 4 is available for attributes subsequently set by this API.
    ;; Creation-time buffer, coding and query options are not retained.
    (cond ((= idx 1) (aref proc 1))
          ((= idx 2) (aref proc 3))
          ((= idx 3) 'pipe)
          ((= idx 4) (aref proc 2))
          ((= idx 5) (or (aref proc 5) 'internal-default-process-filter))
          ((= idx 6) (or (plist-get (aref proc 4) idx)
                        'internal-default-process-sentinel))
          ((= idx 11) nil)
          ((= idx 12) (aref proc 6))
          (t (plist-get (aref proc 4) idx)))))

(defun emacs-process-events--set (proc idx val)
  (emacs-process-events--require-process proc)
  (if (emacs-process-events--processp proc)
      (aset proc idx val)
    (cond ((= idx 1) (aset proc 1 val))
          ((= idx 2) (aset proc 3 val))
          ((= idx 4) (aset proc 2 val))
          ((= idx 5) (aset proc 5 val))
          ((= idx 12) (aset proc 6 val))
          (t (aset proc 4 (plist-put (aref proc 4) idx val)))))
  val)


;;;; --- public API: query / accessor ------------------------------------
;;
;; Note: every name below has a no-op stub in `emacs-stub-bulk.el' (=
;; loaded before us via `emacs-stub.el').  `(unless (fboundp ...))'
;; would therefore SKIP every polyfill below — the stubs are not
;; useful, just placeholders for the host-Emacs C surface.  Switch to
;; a runtime gate keyed on `nl-ffi-call' (= present only on NeLisp
;; standalone) so we override the stubs only when we know we're not
;; actually running under host Emacs (= where the C builtins are
;; canonical and our `defun' would clobber them).

(defconst emacs-process-events--standalone-p
  (fboundp 'nl-ffi-call)
  "Non-nil when the in-process NeLisp FFI primitive exists, signalling
that we are running under standalone NeLisp and the stub-bulk
process-* placeholders should be overridden with real
implementations.")

;;;; --- process-coding-system conversion (Doc 06 C4) --------------------
;;
;; Slot 9 holds a (DECODING . ENCODING) cons (or, for back-compat, a bare
;; symbol meaning both directions).  Incoming bytes are decoded before the
;; filter sees them; outgoing strings are encoded before `send'.  These
;; helpers are defined ungated (no `nl-ffi-call' dependency) so they run and
;; are testable under host Emacs too; only the recv/send call sites that use
;; them are standalone-gated.

(defun emacs-process-events--coding-decoder (coding)
  "Decoding coding-system from CODING (a (DECODE . ENCODE) cons / symbol / nil)."
  (if (consp coding) (car coding) coding))

(defun emacs-process-events--coding-encoder (coding)
  "Encoding coding-system from CODING (a (DECODE . ENCODE) cons / symbol / nil)."
  (if (consp coding) (cdr coding) coding))

(defun emacs-process-events--no-conversion-p (cs)
  "Non-nil when coding-system CS means \"pass raw bytes through unchanged\"."
  (memq cs '(nil binary no-conversion raw-text raw-text-unix)))

(defun emacs-process-events--decode-output (chunk coding)
  "Decode raw output CHUNK per CODING's decoder via the coding machinery.
Identity when the decoder is a no-conversion system, when CHUNK is not a
string, or when `decode-coding-string' is unavailable (Doc 06 C4)."
  (let ((dec (emacs-process-events--coding-decoder coding)))
    (if (or (not (stringp chunk))
            (emacs-process-events--no-conversion-p dec)
            (not (fboundp 'decode-coding-string)))
        chunk
      (emacs-process-coding-convert chunk dec nil))))

(defun emacs-process-events--encode-input (string coding)
  "Encode input STRING per CODING's encoder via the coding machinery.
Identity when the encoder is a no-conversion system, when STRING is not a
string, or when `encode-coding-string' is unavailable (Doc 06 C4)."
  (let ((enc (emacs-process-events--coding-encoder coding)))
    (if (or (not (stringp string))
            (emacs-process-events--no-conversion-p enc)
            (not (fboundp 'encode-coding-string)))
        string
      (emacs-process-coding-convert string enc t))))

(when emacs-process-events--standalone-p

  (defun emacs-process-events--raw-processp (object)
    "Polyfill: return non-nil iff OBJECT is one of our process vectors."
    (emacs-process-events--processp object))

  (defun emacs-process-events--raw-process-name (process) (emacs-process-events--get process 1))
  (defun emacs-process-events--raw-process-status (process)
    (if (and (stringp process) (not (get-process process)))
        nil
      (setq process (emacs-process-events--resolve-process process))
      (if (emacs-process-events--child-process-p process)
          (emacs-process-process-status process)
        (emacs-process-events--get process 4))))
  (defun emacs-process-events--raw-process-id (process)
    (if (memq (emacs-process-events--get process 3)
              '(network-server network-connection pipe))
        nil
      (emacs-process-events--get process 11)))
  (defun emacs-process-events--raw-process-buffer (process) (emacs-process-events--get process 7))
  (defun emacs-process-events--raw-process-filter (process) (emacs-process-events--get process 5))
  (defun emacs-process-events--raw-process-sentinel (process) (emacs-process-events--get process 6))
  (defun emacs-process-events--raw-process-plist (process) (emacs-process-events--get process 8))

  (defun emacs-process-events--raw-process-list ()
    "Polyfill: return the list of every live process vector."
    (let ((live nil))
      (dolist (p emacs-process-events--all)
        (unless (eq (process-status p) 'closed)
          (push p live)))
      (nreverse live)))


  ;; --- mutator -----

  (defun emacs-process-events--raw-set-process-filter (process function)
    (setq function (or function 'internal-default-process-filter))
    (emacs-process-events--set process 5 function)
    function)

  (defun emacs-process-events--raw-set-process-sentinel (process function)
    (setq function (or function 'internal-default-process-sentinel))
    (emacs-process-events--set process 6 function)
    function)

  (defun emacs-process-events--raw-set-process-buffer (process buffer)
    (emacs-process-events--require-process process)
    (unless (or (null buffer) (bufferp buffer))
      (signal 'wrong-type-argument (list 'bufferp buffer)))
    (emacs-process-events--set process 7 buffer)
    buffer)

  (defun set-process-plist (process plist)
    (emacs-process-events--require-process process)
    (unless (listp plist)
      (signal 'wrong-type-argument (list 'listp plist)))
    (emacs-process-events--set process 8 plist)
    plist)

  (defun set-process-coding-system (process &optional decoding encoding)
    "Set PROCESS's (DECODING . ENCODING) coding systems (Doc 06 C4).
ENCODING is now honored (previously only DECODING was stored)."
    (emacs-process-events--set process 9 (cons decoding encoding))
    (cons decoding encoding))

  (defun process-coding-system (process)
    "Return PROCESS's coding systems as a (DECODING . ENCODING) cons.
A bare-symbol slot value (legacy) is widened to (SYM . SYM)."
    (let ((c (emacs-process-events--get process 9)))
      (if (consp c) c (cons c c))))

  (defun set-process-query-on-exit-flag (process flag)
    (emacs-process-events--set process 13 (and flag t))
    flag)

  (defun process-query-on-exit-flag (process)
    (emacs-process-events--get process 13)))


(when emacs-process-events--standalone-p
  ;; Install point for the raw event-provider accessors that no other layer
  ;; extends.  The names that several layers extend (`processp', `process-list',
  ;; `process-status', `process-buffer', `set-process-*') are installed only
  ;; by the single dispatcher table near the end of this file.
  (dolist (name '(process-name process-id process-filter process-sentinel
                  process-plist))
    (fset name (symbol-function
                (intern (concat "emacs-process-events--raw-" (symbol-name name)))))))

;;;; --- public API: I/O -------------------------------------------------

(defun process-id-fd (process)
  "Return the underlying libc fd for PROCESS.
Provided so the eventloop can build pollfd arrays."
  (emacs-process-events--get process 2))

(when emacs-process-events--standalone-p

  (defun process-send-string (process string)
    "Polyfill: send STRING to PROCESS via libc `send'.
Loops on partial writes / EAGAIN until all bytes are accepted by
the kernel.  Returns nil; signals on hard error (= ECONNRESET / EPIPE).

Perf (2026-05-12): the common case is that `send(2)' accepts the
whole STRING in one syscall (UNIX socket buffer is ~200 kB).  The
prior unconditional `(substring string i n)' allocation on every
iteration cost ~3 s on 20 kB payloads in NeLisp standalone because
the runtime's `substring' walks/copies the source byte-by-byte.
Fast-path: when no bytes have been sent yet, pass STRING in as-is;
only fall through to `substring' on the rare partial-write retry."
    (unless (stringp string)
      (signal 'wrong-type-argument (list 'stringp string)))
    (setq process (emacs-process-events--resolve-process process))
    (unless (memq (process-status process) '(run open stop))
      (error "Process %s not running: finished\n" (process-name process)))
    ;; C4: encode the string per the process's encoding coding-system before
    ;; the bytes go on the wire (identity for utf-8 / no-conversion).
    (setq string (emacs-process-events--encode-input
                  string (emacs-process-events--get process 9)))
    (let ((fd (process-id-fd process))
          (pipe (memq (emacs-process-events--get process 3) '(pipe pipe-process)))
          (i 0)
          (n (length string)))
      (while (< i n)
        (let* ((chunk (if (= i 0) string (substring string i n)))
               (sent (if pipe (emacs-network-ffi--write fd chunk)
                       (emacs-network-ffi--send fd chunk 0))))
          (cond
           ((and (integerp sent) (> sent 0)) (setq i (+ i sent)))
           ((and (integerp sent) (zerop sent))
            (signal 'file-error
                    (list "process-send-string: peer closed connection")))
           (t
            (let ((errno (emacs-network-ffi--errno)))
              (cond
               ((or (= errno emacs-network-ffi-EAGAIN)
                    (= errno emacs-network-ffi-EINTR))
                (when (fboundp 'sit-for) (sit-for 0.001)))
               (t (signal 'file-error
                          (list (format "process-send-string: errno=%d"
                                        errno))))))))))
      nil))

  (defun process-send-region (process start end)
    "Send the current buffer's region to PROCESS."
    (setq process (emacs-process-events--resolve-process process))
    (process-send-string
     process (buffer-substring-no-properties start end)))

  (defun delete-process (&optional process)
    "Polyfill: close the underlying fd, fire the sentinel, drop from registry."
    (setq process (emacs-process-events--resolve-process process))
    (let ((fd (process-id-fd process)))
      (when (and fd (>= fd 0))
        (emacs-network-ffi--close fd)
        (remhash fd emacs-process-events--by-fd))
      (emacs-process-events--set process 4 'closed)
      (emacs-process-events--set process 2 -1)
      (let ((sent (emacs-process-events--get process 6)))
        (when (functionp sent)
          (condition-case nil
              (funcall sent process "deleted by user\n")
            (error nil))))
      nil)))


;;;; --- private API: child registration / dispatch ----------------------

(defun emacs-process-events--register (proc)
  "Add PROC to the by-fd registry + the all-list."
  (let ((fd (process-id-fd proc)))
    (when (and fd (>= fd 0))
      (puthash fd proc emacs-process-events--by-fd))
    (push proc emacs-process-events--all))
  proc)

(defun emacs-process-events--lookup-by-fd (fd)
  (gethash fd emacs-process-events--by-fd))

(defun emacs-process-events--all-fds ()
  "Return the list of fds for live registered processes.
Derived from the all-process list rather than `maphash' over the by-fd table:
the pure-elisp standalone reader's `maphash' does not iterate (it returns with
the callback never run), which silently emptied the eventloop poll set and made
async filters never fire (Doc 06 C1)."
  (let ((fds nil))
    (dolist (proc emacs-process-events--all)
      (let ((fd (process-id-fd proc)))
        (when (and (integerp fd) (>= fd 0)
                   (not (memq (emacs-process-events--get proc 4) '(closed stop exit signal)))
                   (not (eq (emacs-process-events--get proc 5) t)))
          (push fd fds))))
    fds))

(defun emacs-process-events-dispatch-pending (&optional process just-this-one)
  "Poll registered network/pipe fds without waiting; dispatch ready callbacks.
Return activity for PROCESS, or any activity when nil.  Native subprocess
reaping belongs to emacs-process; this registry never reaps unrelated PIDs."
  (let* ((fds (if (and process just-this-one)
                  (list (process-id-fd process))
                (emacs-process-events--all-fds)))
         (count (length fds)) (any nil))
    (when (> count 0)
      (let ((buf (nl-ffi-malloc (* count 8))) (index 0))
        (unwind-protect
            (progn
              (dolist (fd fds)
                (nl-ffi-write-i32 buf (* index 8) fd)
                (nl-ffi-write-i16 buf (+ (* index 8) 4) 1)
                (nl-ffi-write-i16 buf (+ (* index 8) 6) 0)
                (setq index (1+ index)))
              (when (> (emacs-network-ffi--call
                        "poll" [:sint32 :pointer :sint32 :sint32] buf count 0) 0)
                (setq index 0)
                (dolist (fd fds)
                  (let ((target (emacs-process-events--lookup-by-fd fd)))
                    (when (and target (/= 0 (nl-ffi-read-i16 buf (+ (* index 8) 6))))
                      (let ((activity nil))
                        (if (eq (emacs-process-events--get target 3) 'network-server)
                            (let ((child t))
                              (while child
                                (setq child (emacs-process-events--accept-child target))
                                (when child (setq activity t))))
                          (setq activity (emacs-process-events--read-and-dispatch target)))
                        (when (and activity (or (null process) (eq process target)))
                          (setq any t)))))
                  (setq index (1+ index)))))
          (nl-ffi-free buf))))
    (let ((reaped (emacs-process-events--reap-children)))
      (when (and reaped
                 (or (null process)
                     (and (vectorp process) (> (length process) 8)
                          (eq (aref process 0) :emacs-process-events)
                          (assoc (plist-get (aref process 8) :pid) reaped))))
        (setq any t)))
    any))

;;;; --- SIGCHLD-fallback child reaping (Doc 06 C2) ----------------------
;;
;; The pure-elisp standalone reader cannot run Lisp from a C signal handler, so
;; a true async SIGCHLD reaper is out of reach; instead we poll `wait4(-1,
;; WNOHANG)' from the event loop (the fallback the design calls for).  Sub-
;; process procs carry their OS pid in the plist (`:pid'); a reaped pid is
;; matched back to its proc to update status + fire the sentinel.

(defun emacs-process-events--wait-exited-p (status)
  "Non-nil if wait(2) STATUS indicates a normal exit (WIFEXITED)."
  (= 0 (logand status #x7f)))

(defun emacs-process-events--wait-exit-code (status)
  "WEXITSTATUS(STATUS): the child's exit code (low 8 bits of status >> 8)."
  (logand (ash status -8) #xff))

(defun emacs-process-events--wait-signal (status)
  "WTERMSIG(STATUS): the signal that killed the child, or 0 on normal exit."
  (logand status #x7f))

(defun emacs-process-events--lookup-by-pid (pid)
  "Find a registered process whose plist `:pid' equals PID, or nil.
Scans the all-process list (the standalone reader's `maphash' does not
iterate; see `emacs-process-events--all-fds')."
  (let ((found nil) (rest emacs-process-events--all))
    (while (and rest (not found))
      (let ((p (car rest)))
        (when (eql pid (plist-get (emacs-process-events--get p 8) :pid))
          (setq found p)))
      (setq rest (cdr rest)))
    found))

(defun emacs-process-events--reap-children ()
  "Reap only tracked pipe children; leave other process owners' PIDs alone."
  (let ((reaped nil))
    (dolist (proc (copy-sequence emacs-process-events--all))
      (let ((pid (plist-get (emacs-process-events--get proc 8) :pid)))
        (when (and (integerp pid) (> pid 0)
                   (not (memq (emacs-process-events--get proc 4) '(exit signal))))
          (let ((buf (nl-ffi-malloc 8)))
            (unwind-protect
                (when (= pid (emacs-network-ffi--call
                              "wait4" [:sint32 :sint32 :pointer :sint32 :sint32]
                              pid buf 1 0))
                  (let* ((status (nl-ffi-read-i32 buf 0))
                         (exited (emacs-process-events--wait-exited-p status))
                         (code (emacs-process-events--wait-exit-code status)))
                    (push (cons pid code) reaped)
                    (emacs-process-events--set proc 4 (if exited 'exit 'signal))
                    (let ((sent (emacs-process-events--get proc 6)))
                      (when (functionp sent)
                        (funcall sent proc (if exited
                                               (format "finished with code %d\n" code)
                                             (format "terminated by signal %d\n"
                                                     (emacs-process-events--wait-signal status))))))))
              (nl-ffi-free buf))))))
    (nreverse reaped)))

(defun emacs-process-events--accept-child (server)
  "Server fd is poll-ready: accept the next pending connection.
Creates a connection process inheriting filter / sentinel / coding
/ buffer from SERVER's plist, fires its sentinel with `(:open ...)`,
returns the new process or nil on EAGAIN / error."
  (let* ((sfd (process-id-fd server))
         (cfd (emacs-network-ffi--accept sfd)))
    (cond
     ((or (not (integerp cfd)) (< cfd 0))
      ;; EAGAIN is not interesting — caller will re-poll.
      nil)
     (t
      (emacs-network-ffi--set-nonblocking cfd)
      ;; Read the listener's own slots: the public accessors may belong to
      ;; another process provider and answer nil for this registry's vectors.
      (let* ((id (cl-incf emacs-process-events--id-counter))
             (cname (format "%s<%d>" (process-name server) cfd))
             (proc (emacs-process-events--make-vec
                    cname cfd 'network-connection 'open
                    (emacs-process-events--get server 5)
                    (emacs-process-events--get server 6)
                    (emacs-process-events--get server 7)
                    ;; Inherit a shallow copy of the listener's plist —
                    ;; vendor server.el authenticates local clients via
                    ;; the child's `(process-get proc :authenticated)'
                    ;; which Emacs copies from the server (M14).
                    (append (emacs-process-events--get server 8) nil)
                    (emacs-process-events--get server 9) ; coding
                    sfd
                    id)))
        (when (aref server 14)
          (aset proc 14 (plist-put (copy-sequence (aref server 14))
                                   :server nil)))
        (emacs-process-events--register proc)
        (let ((sent (emacs-process-events--get server 6)))
          (when (functionp sent)
            (condition-case err
                (funcall sent proc "open\n")
              (error
               (when (fboundp 'nelisp--write-stderr-line)
                 (nelisp--write-stderr-line
                  (format "[emacs-process-events] sentinel ERR on accept: %S"
                          err)))))))
        proc)))))

(defun emacs-process-events--read-fd (fd max-bytes)
  "FFI: ssize_t read(FD, buf, MAX-BYTES) for a pipe-subprocess fd (Doc 06 C1).
Pipe fds are not sockets, so `recv(2)' (ENOTSOCK) cannot be used; plain
`read(2)' is.  Returns a string (\"\" at EOF), :would-block on EAGAIN,
:interrupted on EINTR, or nil on any other error."
  (let* ((buf (nl-ffi-malloc max-bytes))
         (got (emacs-network-ffi--call
               "read" [:sint64 :sint32 :pointer :sint64] fd buf max-bytes))
         (result nil))
    (cond
     ((and (integerp got) (>= got 0))
      (setq result (if (zerop got) "" (nl-ffi-read-bytes buf got))))
     ((integerp got)
      (let ((errno (emacs-network-ffi--errno)))
        (cond
         ((= errno emacs-network-ffi-EAGAIN) (setq result :would-block))
         ((= errno emacs-network-ffi-EINTR)  (setq result :interrupted))
         (t (setq result nil))))))
    (nl-ffi-free buf)
    result))

(defun emacs-process-events--read-chunk (proc fd)
  "Read up to 4096 bytes from PROC's FD, picking read(2) vs recv(2) by type.
Pipe-subprocess fds (kind `pipe-process') use `read(2)'; socket fds use
`recv(2)' (Doc 06 C1)."
  (if (memq (emacs-process-events--get proc 3) '(pipe pipe-process))
      (emacs-process-events--read-fd fd 4096)
    (emacs-network-ffi--recv fd 4096 0)))

(defun emacs-process-events--read-and-dispatch (proc)
  "Connection PROC has data ready: read + fire filter.
Returns t if dispatch happened, nil if peer closed."
  (let* ((fd (process-id-fd proc))
         (chunk (emacs-process-events--read-chunk proc fd)))
    (cond
     ((eq chunk :would-block) nil)
     ((eq chunk :interrupted) nil)
     ((or (null chunk) (and (stringp chunk) (= 0 (length chunk))))
      (emacs-network-ffi--close fd)
      (remhash fd emacs-process-events--by-fd)
      (emacs-process-events--set proc 2 -1)
      (unless (and (memq (emacs-process-events--get proc 3) '(pipe pipe-process))
                   (integerp (plist-get (emacs-process-events--get proc 8) :pid)))
        (emacs-process-events--set proc 4 'closed)
        (let ((sent (emacs-process-events--get proc 6)))
          (when (functionp sent)
            (save-current-buffer
              (save-match-data
                (funcall sent proc "connection broken by remote peer\n"))))))
      t)
     ((stringp chunk)
      (let ((filt (or (emacs-process-events--get proc 5)
                      ;; As GNU, output goes to the process buffer when
                      ;; no filter was given.
                      (and (emacs-process-events--get proc 7)
                           (fboundp 'internal-default-process-filter)
                           'internal-default-process-filter)))
            ;; C4: decode the raw bytes per the process's decoding
            ;; coding-system before the filter sees them.
            (text (emacs-process-events--decode-output
                   chunk (emacs-process-events--get proc 9))))
        (when (functionp filt)
          (condition-case err
              (funcall filt proc text)
            (error
             (when (fboundp 'nelisp--write-stderr-line)
               (nelisp--write-stderr-line
                (format "[emacs-process-events] filter ERR: %S" err)))))))
      t)
     (t nil))))


;;;; --- TCP contact information -----------------------------------------

(defun emacs-process-events--tcp-contact (args host service server fd)
  "Return the contact plist of the TCP process made from ARGS.
HOST and SERVICE are what was asked for, SERVER non-nil for a listener
and FD its socket.  A SERVICE of t is replaced by the port bound."
  (let* ((port (if (eq service t)
                   (emacs-network-ffi-local-port fd)
                 service))
         (name (cond ((eq host 'local) "127.0.0.1") (t host)))
         (address (cond ((member name '("127.0.0.1" "localhost"))
                         (vector 127 0 0 1 port))
                        ((and (stringp name)
                              (string-match-p
                               "\\`[0-9]+\\(\\.[0-9]+\\)\\{3\\}\\'" name))
                         (vconcat (mapcar #'string-to-number
                                          (split-string name "\\."))
                                  (list port)))
                        (t (vector 0 0 0 0 port))))
         (contact (copy-sequence args)))
    (setq contact (plist-put contact :host name))
    (setq contact (plist-put contact :service port))
    (plist-put contact (if server :local :remote) address)))

(defun emacs-process-events--tcp-process-p (object)
  "Return non-nil if OBJECT is a TCP process of this provider."
  (and (emacs-process-events--processp object)
       (> (length object) 14)
       (aref object 14)))

(defun emacs-process-events--tcp-process-contact (_next process &optional key _no-block)
  "Return the contact information of the TCP PROCESS, or its field KEY."
  (let ((contact (aref process 14)))
    (cond ((null key) (list (plist-get contact :host)
                            (plist-get contact :service)))
          ((eq key t) contact)
          (t (plist-get contact key)))))


;;;; --- public API: make-network-process --------------------------------
;;
;; `make-network-process' has a no-op stub in `emacs-stub-bulk.el', so
;; we override unconditionally on standalone (= same gate as the
;; getters/setters above).  Under host Emacs this whole module never
;; loads (it is only added to load-path by the standalone driver).

(when emacs-process-events--standalone-p
  (defun make-network-process (&rest args)
    "Polyfill: open a network socket process described by keyword ARGS.

Supported keywords (subset of host Emacs):
  :name NAME              — required, used for diagnostic identity
  :family local            — only AF_UNIX is supported in Phase 7
  :service PATH            — required: socket path (UNIX domain)
  :server BACKLOG-OR-T     — non-nil → bind+listen; nil/missing → connect
  :sentinel FN             — process-status change callback
  :filter FN               — incoming-data callback (server CHILD only)
  :buffer BUFFER           — process buffer (passed back to filter)
  :coding CODING           — decoding for incoming bytes (informational)
  :plist PLIST             — initial property list

Unsupported keywords (= AF_INET / TLS / etc) are silently ignored.
Returns the process vector on success, signals `file-error' on failure."
    (let ((name nil) (family nil) (service nil) (server nil)
          (sentinel nil) (filter nil) (buffer nil)
          (coding nil) (plist nil))
      (let ((tail args))
        (while tail
          (let ((k (car tail)) (v (cadr tail)))
            (cond
             ((eq k :name) (setq name v))
             ((eq k :family) (setq family v))
             ((eq k :service) (setq service v))
             ((eq k :server) (setq server v))
             ((eq k :sentinel) (setq sentinel v))
             ((eq k :filter) (setq filter v))
             ((eq k :buffer) (setq buffer v))
             ((eq k :coding) (setq coding v))
             ((eq k :plist) (setq plist v)))
            (setq tail (cddr tail)))))
      (unless (stringp name)
        (error ":name value not a string"))
      (unless (or (null family) (integerp family)
                  (memq family '(local ipv4 ipv6)))
        (error "Unknown address family"))
      ;; As GNU, a port (a number, t, or digits with :host) without
      ;; :family asks for an internet connection.
      (when (and (null family)
                 (or (integerp service) (eq service t)
                     (plist-get args :host)))
        (setq family 'ipv4))
      (when (and (eq family 'ipv4) (stringp service)
                 (string-match-p "\\`[0-9]+\\'" service))
        (setq service (string-to-number service)))
      (when (or (null family) (eq family 'local))
        (unless (stringp service)
          (signal 'wrong-type-argument (list 'stringp service))))
      (unless (or (null family) (eq family 'local) (eq family 'ipv4))
        (signal 'file-error
                (list (format "make-network-process: only :family local / ipv4 supported in Phase 7b, got %S"
                              family))))
      ;; Pick the right ffi entry per family.  For `local' the
      ;; `service' is the socket-file path; for `ipv4' it is the
      ;; port number (= integer), plus the optional `:host' arg.
      (let* ((id (cl-incf emacs-process-events--id-counter))
             (host-key (plist-get args :host))
             (fd (cond
                  ((and server (eq family 'ipv4))
                   (emacs-network-ffi-server-tcp
                    (or host-key 'local) (if (eq service t) 0 service)
                    (if (numberp server) server 16)))
                  ((eq family 'ipv4)
                   (emacs-network-ffi-client-tcp
                    (or host-key 'local) service))
                  (server
                   (emacs-network-ffi-server-unix
                    service
                    (if (numberp server) server 16)))
                  (t
                   (emacs-network-ffi-client-unix service)))))
        (when (and (consp fd) (eq (car fd) :error))
          (emacs-process-events--signal-network-error fd))
        (let ((proc (emacs-process-events--make-vec
                     name fd
                     (if server 'network-server 'network-connection)
                     (if server 'listen 'open)
                     filter sentinel buffer plist coding nil id)))
          (when (eq family 'ipv4)
            (aset proc 14 (emacs-process-events--tcp-contact
                           args (or host-key 'local) service server fd)))
          (emacs-process-events--register proc)
          ;; As make-network-process in process.c, without a :coding the
          ;; bindings of `coding-system-for-read' and -write decide.
          (when (and (null coding)
                     (or (bound-and-true-p coding-system-for-read)
                         (bound-and-true-p coding-system-for-write)))
            (set-process-coding-system proc
                                       (bound-and-true-p coding-system-for-read)
                                       (bound-and-true-p coding-system-for-write)))
          proc)))))


(defun emacs-process-events--child-process-p (process)
  (and (fboundp 'emacs-process--native-process-p)
       (or (emacs-process--native-process-p process)
           (emacs-process--fallback-process-p process))))

(defun emacs-process-events--dispatch1 (name proc)
  "Call NAME's child or event owner on PROC, whichever owns the process."
  (if (and (fboundp 'emacs-cc-pipe-process-1--core-call)
           (emacs-cc-pipe-process-1--core-pipe-p proc))
      (emacs-cc-pipe-process-1--core-call name (list proc))
    (funcall (get name (if (emacs-process-events--child-process-p proc)
                           'emacs-process-events--child-owner
                         'emacs-process-events--event-owner))
             proc)))

(defun emacs-process-events--combined-list ()
  (let ((result (funcall (get 'process-list 'emacs-process-events--event-owner))))
    (dolist (process (emacs-process-process-list))
      (unless (memq process result)
        (setq result (append result (list process)))))
    result))

(defun emacs-process-events--capture-owner-functions ()
  "Save this provider's raw public process functions before merging owners.
This runs on every reload after the raw definitions above have been
re-evaluated, and also runs when the facade has not loaded yet."
  (dolist (name '(process-name process-id process-filter process-sentinel
                  process-plist
                  process-query-on-exit-flag set-process-plist
                  set-process-query-on-exit-flag process-send-string
                  delete-process))
    (when (fboundp name)
      (put name 'emacs-process-events--event-owner (symbol-function name)))))

;; The core buffer-pipe file owns the public names `processp',
;; `process-status', `process-exit-status', `process-buffer',
;; `set-process-buffer', `process-mark', `process-get', `process-put' and
;; `make-pipe-process' and exposes `nelisp-process-kind-register'.  This
;; provider only registers handlers for its own process kinds.  The runtime
;; image loads the core file on demand, so load it before registering.
(when (and emacs-process-events--standalone-p
           (not (fboundp 'nelisp-process-kind-register)))
  (condition-case nil (require 'nelisp-process-buffer) (error nil)))

(when emacs-process-events--standalone-p
  (emacs-process-events--capture-owner-functions))

(when (and emacs-process-events--standalone-p (fboundp 'emacs-process-processp))
  ;; Keep both owners. A late event-provider load must not erase child
  ;; accessors, while child bridges must not steal event-owned vectors.
  (dolist (entry '((process-name emacs-process-process-name)
                   (process-id emacs-process-process-id)
                   (process-exit-status emacs-process-process-exit-status)
                   (process-filter emacs-process-process-filter)
                   (process-sentinel emacs-process-process-sentinel)
                   (process-plist emacs-process-process-plist)
                   (process-query-on-exit-flag emacs-process-process-query-on-exit-flag)))
    (let ((name (car entry)))
      (cond
       ;; Core-owned name: the event owner is the primitive the core falls
       ;; back to, and this provider only registers a handler.
       ((and (eq name 'process-exit-status)
             (fboundp 'nelisp-process-kind-register)
             (boundp 'nelisp-process-buffer--original-exit))
        (put name 'emacs-process-events--event-owner
             nelisp-process-buffer--original-exit)
        (put name 'emacs-process-events--child-owner
             (symbol-function (cadr entry)))
        (unless (get name 'emacs-process-events--registered)
          (put name 'emacs-process-events--registered t)
          (nelisp-process-kind-register
           name #'emacs-process-events--not-core-pipe-p
           (lambda (_next proc)
             (emacs-process-events--dispatch1 'process-exit-status proc)))))
       (t
        (put name 'emacs-process-events--event-owner (symbol-function name))
        (put name 'emacs-process-events--child-owner
             (symbol-function (cadr entry)))
        ;; A real closure (lexical), not a quoted lambda: a dynamically bound
        ;; `process' leaked into the child owners' status reads.
        (fset name
              (let ((name name))
                (lambda (proc)
                  (emacs-process-events--dispatch1 name proc))))))))
  (dolist (entry '((set-process-plist emacs-process-set-process-plist)
                   (set-process-query-on-exit-flag emacs-process-set-process-query-on-exit-flag)
                   (process-send-string emacs-process-process-send-string)))
    (let ((name (car entry)))
      (put name 'emacs-process-events--event-owner (symbol-function name))
      (put name 'emacs-process-events--child-owner (symbol-function (cadr entry)))
      (fset name
            `(lambda (process value)
               (when (eq ',name 'process-send-string)
                 (unless (stringp value)
                   (signal 'wrong-type-argument (list 'stringp value)))
                 (setq process (emacs-process-events--resolve-process process)))
               (funcall (get ',name
                             (if (emacs-process-events--child-process-p process)
                                 'emacs-process-events--child-owner
                               'emacs-process-events--event-owner)) process value)))))
;; GNU subr.el defines `process-get'/`process-put' over `process-plist'.
  ;; The child-process layer's versions do not know this registry's
  ;; vectors, so server.el could not read a connection's :authenticated.
  (dolist (name '(process-get process-put))
    (unless (get name 'emacs-process-events--plist-owner)
      (put name 'emacs-process-events--plist-owner (symbol-function name))))
  (fset 'process-get
        (lambda (process propname)
          (if (and (vectorp process) (> (length process) 0)
                   (eq (aref process 0) :emacs-process-events))
              (plist-get (emacs-process-events--get process 8) propname)
            (funcall (get 'process-get 'emacs-process-events--plist-owner)
                     process propname))))
  (fset 'process-put
        (lambda (process propname value)
          (if (and (vectorp process) (> (length process) 0)
                   (eq (aref process 0) :emacs-process-events))
              (emacs-process-events--set
               process 8 (plist-put (emacs-process-events--get process 8)
                                    propname value))
            (funcall (get 'process-put 'emacs-process-events--plist-owner)
                     process propname value))))
  (put 'delete-process 'emacs-process-events--event-owner (symbol-function 'delete-process))
  (fset 'delete-process
        '(lambda (&optional process)
           (interactive (list 'message))
           (setq process
                 (if (and (stringp process)
                          (not (get-process process))
                          (fboundp 'emacs-process-builtins--resolve-process))
                     (emacs-process-builtins--resolve-process process)
                   (emacs-process-events--resolve-process process)))
           (if (and (fboundp 'emacs-cc-pipe-process-1--core-call)
                    (emacs-cc-pipe-process-1--core-pipe-p process))
               (emacs-cc-pipe-process-1--core-call 'delete-process (list process))
             (if (emacs-process-events--child-process-p process)
               (progn (emacs-process-delete-process process) nil)
             (funcall (get 'delete-process 'emacs-process-events--event-owner) process)))))
  nil)

;;;; --- single public-name dispatcher ------------------------------------

;;
;; Every standard process function that more than one emacs-lib layer
;; extends is installed here, exactly once, by the table below.  The
;; function installed for NAME runs the handlers registered for NAME with
;; `emacs-process-events-register-handler' (newest first, a handler
;; applies when its predicate accepts the first argument), then falls back
;; to the terminal behavior: this provider's event vectors or the child
;; owner, or the previous (core) definition of NAME.  Other emacs-lib units
;; (server polyfills, pipe processes) register handlers; they never install
;; these public names themselves.
;;
;; When the core exposes `nelisp-process-kind-register' (see the
;; core-patches note in the lane notes), the names the core file owns are
;; registered there instead of being installed from this file.

(defconst emacs-process-events--registry-names
  '(make-pipe-process process-mark process-get process-put process-status
    process-exit-status processp process-buffer set-process-buffer)
  "Public names the core registry can extend when it is present.")

(defconst emacs-process-events--owner-table
  '((processp emacs-process-events--raw-processp nil)
    (process-list emacs-process-events--raw-process-list
                  emacs-process-process-list)
    (process-status emacs-process-events--raw-process-status
                    emacs-process-process-status)
    (process-buffer emacs-process-events--raw-process-buffer
                    emacs-process-process-buffer)
    (set-process-filter emacs-process-events--raw-set-process-filter
                        emacs-process-set-process-filter)
    (set-process-sentinel emacs-process-events--raw-set-process-sentinel
                          emacs-process-set-process-sentinel)
    (set-process-buffer emacs-process-events--raw-set-process-buffer
                        emacs-process-set-process-buffer))
  "Rows of (NAME EVENT-OWNER CHILD-OWNER) saved as symbol properties.")

(defun emacs-process-events-register-handler (name predicate function)
  "Extend public process function NAME with FUNCTION for some processes.
PREDICATE, called with NAME's first argument, selects the calls FUNCTION
handles (nil selects every call).  FUNCTION is called as
\(FUNCTION NEXT ARGS...) where NEXT continues with the older handlers."
  (if (and (fboundp 'nelisp-process-kind-register)
           (memq name emacs-process-events--registry-names))
      (nelisp-process-kind-register name predicate function)
    (let ((kept nil))
      (dolist (h (get name 'emacs-process-events--handlers))
        (unless (eq (cdr h) function) (push h kept)))
      (put name 'emacs-process-events--handlers
           (cons (cons predicate function) (nreverse kept)))))
  function)

(defun emacs-process-events--terminal (name args)
  "Run the provider's own behavior of public function NAME on ARGS."
  (cond
   ;; A core buffer pipe is owned by the core; read its channel.
   ((and args (fboundp 'emacs-cc-pipe-process-1--core-call)
         (emacs-cc-pipe-process-1--core-pipe-p (car args)))
    (emacs-cc-pipe-process-1--core-call name args))
   ((eq name 'processp)
    (or (funcall (get 'processp 'emacs-process-events--event-owner) (car args))
        (and (fboundp 'emacs-process-processp)
             (emacs-process-processp (car args)))))
   ((and (eq name 'process-list) (fboundp 'emacs-process-processp))
    (emacs-process-events--combined-list))
   ((get name 'emacs-process-events--event-owner)
    (apply (get name (if (and (get name 'emacs-process-events--child-owner)
                              (emacs-process-events--child-process-p (car args)))
                         'emacs-process-events--child-owner
                       'emacs-process-events--event-owner))
           args))
   ((get name 'emacs-process-events--base)
    (apply (get name 'emacs-process-events--base) args))
   (t (signal 'void-function (list name)))))

(defun emacs-process-events--run-from (name handlers args)
  "Call the first applicable handler of HANDLERS for NAME, else the terminal."
  (while (and handlers (car (car handlers))
              (not (funcall (car (car handlers)) (car args))))
    (setq handlers (cdr handlers)))
  (if handlers
      (let ((rest (cdr handlers)))
        (apply (cdr (car handlers))
               (lambda (&rest more)
                 (emacs-process-events--run-from name rest more))
               args))
    (emacs-process-events--terminal name args)))

(defun emacs-process-events--contact-around (_orig &rest args)
  "Run the handlers registered for `process-contact', then the prelude base."
  (emacs-process-events--run-from
   'process-contact (get 'process-contact 'emacs-process-events--handlers) args))

(defun emacs-process-events--not-core-pipe-p (object)
  "Return non-nil unless OBJECT is a core buffer pipe."
  (not (and (fboundp 'nelisp-process-buffer-p) (nelisp-process-buffer-p object))))

(when emacs-process-events--standalone-p
  (dolist (row emacs-process-events--owner-table)
    (put (car row) 'emacs-process-events--event-owner
         (symbol-function (nth 1 row)))
    (when (and (nth 2 row) (fboundp 'emacs-process-processp))
      (put (car row) 'emacs-process-events--child-owner
           (symbol-function (nth 2 row)))))
  ;; The one installer of the names no other unit owns.  Names the core
  ;; owns go through its registry (below); `process-contact' belongs to the
  ;; prelude and is extended by advice.
  (dolist (name '(process-list set-process-filter set-process-sentinel))
    (when (and (fboundp name)
               (not (eq (get name 'emacs-process-events--dispatcher)
                        (symbol-function name))))
      (put name 'emacs-process-events--base (symbol-function name)))
    (fset name (let ((name name))
                 (lambda (&rest args)
                   (emacs-process-events--run-from
                    name (get name 'emacs-process-events--handlers) args))))
    (put name 'emacs-process-events--dispatcher (symbol-function name)))
  (when (and (fboundp 'advice-add) (fboundp 'process-contact)
             (not (advice-member-p #'emacs-process-events--contact-around
                                   'process-contact)))
    (put 'process-contact 'emacs-process-events--base
         (symbol-function 'process-contact))
    (advice-add 'process-contact :around #'emacs-process-events--contact-around))
  (emacs-process-events-register-handler
   'process-contact #'emacs-process-events--tcp-process-p
   #'emacs-process-events--tcp-process-contact)
  ;; The provider's own behavior is a handler of the core registry too.
  (when (fboundp 'nelisp-process-kind-register)
    (dolist (row emacs-process-events--owner-table)
      (let ((name (car row)))
        (when (and (memq name emacs-process-events--registry-names)
                   (not (get name 'emacs-process-events--registered)))
          (put name 'emacs-process-events--registered t)
          (nelisp-process-kind-register
           name #'emacs-process-events--not-core-pipe-p
           (lambda (_next &rest args)
             (emacs-process-events--terminal name args))))))))

(when emacs-process-events--standalone-p
  (require 'emacs-process-coding)
  (fset 'process-coding-system #'emacs-process-coding-get)
  (fset 'set-process-coding-system #'emacs-process-coding-set))

(provide 'emacs-process-events)

;;; emacs-process-events.el ends here
