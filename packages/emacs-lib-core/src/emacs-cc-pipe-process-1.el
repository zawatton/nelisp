;;; emacs-cc-pipe-process-1.el --- Pipe process object ownership -*- lexical-binding: t; -*-

;;; Commentary:

;; The NeLisp core owns the one pipe representation (`nelisp-process-buffer-make',
;; returned by `make-pipe-process').  This unit keeps the shared accept-output
;; wait, `get-process', `process-command' and the default filter, and adds
;; stateless GNU-visible delegates that read the core channel (process-type,
;; process-name, process-contact, process-list membership, delete-process,
;; set-process-filter and process-filter).  Load it after the LIB process and
;; event providers.

;;; Code:

(defun emacs-cc-pipe-process-1--poll (fds timeout-ms)
  "Return (FD . REVENTS) entries ready within TIMEOUT-MS milliseconds.
Poll through the bundled FFI adapter without loading the optional event
loop, whose compatibility definitions would replace this unit's dispatcher."
  (if (null fds)
      (progn
        (when (> timeout-ms 0)
          (emacs-network-ffi--call
           "usleep" [:sint32 :sint32] (* 1000 timeout-ms)))
        nil)
    ;; Linux struct pollfd is i32 fd, i16 events, i16 revents.
    (let* ((n (length fds)) (buf (nl-ffi-malloc (* n 8))) (i 0))
      (unwind-protect
          (progn
            (dolist (fd fds)
              (let ((off (* i 8)))
                (nl-ffi-write-i32 buf off fd)
                (nl-ffi-write-i16 buf (+ off 4) 1) ; POLLIN
                (nl-ffi-write-i16 buf (+ off 6) 0))
              (setq i (1+ i)))
            (let ((rc (emacs-network-ffi--call
                       "poll" [:sint32 :pointer :sint32 :sint32]
                       buf n timeout-ms))
                  (ready nil))
              (when (and (integerp rc) (> rc 0))
                (setq i 0)
                (dolist (fd fds)
                  (let ((revents (nl-ffi-read-i16 buf (+ (* i 8) 6))))
                    ;; HUP/ERR also require dispatch to observe EOF/errors.
                    (unless (zerop revents) (push (cons fd revents) ready)))
                  (setq i (1+ i))))
              (nreverse ready)))
        (nl-ffi-free buf)))))

(defun emacs-cc-pipe-process-1--get-process (name)
  "Return a registered process named NAME, or NAME if it is a process."
  (cond
   ((processp name) name)
   ;; Keep the prelude's existing internal representation accepted.
   ((and (vectorp name) (= (length name) 7)
         (eq (aref name 0) 'pipe-process)) name)
   ((not (stringp name)) (signal 'wrong-type-argument (list 'stringp name)))
   (t (catch 'found
        (dolist (process (process-list))
          (when (equal (process-name process) name)
            (throw 'found process)))
        nil))))

(declare-function nelisp-process-buffer-user-plist "nelisp-process-buffer"
                  (process))

(defun emacs-cc-pipe-process-1--core-pipe-p (object)
  "Return non-nil when OBJECT is a core buffer pipe channel."
  (and (fboundp 'nelisp-process-buffer-p) (nelisp-process-buffer-p object)))

(defun emacs-cc-pipe-process-1--process-contact (next process &optional key no-block)
  "Return PROCESS's contact information or the field specified by KEY.
NEXT continues with the previous owner."
  (unless (or (processp process)
              (and (vectorp process) (= (length process) 7)
                   (eq (aref process 0) 'pipe-process)))
    (signal 'wrong-type-argument (list 'processp process)))
  (funcall next process key no-block))

(defun emacs-cc-pipe-process-1--core-call (name args)
  "Run public process function NAME on core buffer pipe ARGS.
Stateless: every answer is read from, or written to, the core channel."
  (let ((process (car args)))
    (cond
     ((eq name 'processp) t)
     ((eq name 'process-name) (aref process 1))
     ((eq name 'process-type) 'pipe)
     ((eq name 'process-id) nil)
     ((eq name 'process-query-on-exit-flag)
      (not (process-get process :noquery)))
     ((eq name 'set-process-query-on-exit-flag)
      (process-put process :noquery (not (cadr args)))
      (cadr args))
     ((eq name 'set-process-plist)
      ;; The channel keeps its options as keywords ahead of the user's part.
      (let ((tail (aref process 4))
            (options nil))
        (while (keywordp (car tail))
          (setq options (cons (cadr tail) (cons (car tail) options))
                tail (cddr tail)))
        (aset process 4 (append (nreverse options) (cadr args)))
        (cadr args)))
     ((eq name 'process-plist)
      (nelisp-process-buffer-user-plist process))
     ((eq name 'process-filter)
      (or (process-get process :filter) 'internal-default-process-filter))
     ((eq name 'set-process-filter)
      (process-put process :filter (cadr args))
      (or (cadr args) 'internal-default-process-filter))
     ((eq name 'process-sentinel)
      (or (process-get process :sentinel) 'internal-default-process-sentinel))
     ((eq name 'set-process-sentinel)
      (process-put process :sentinel (cadr args))
      (or (cadr args) 'internal-default-process-sentinel))
     ((eq name 'delete-process)
      ;; As in GNU, deleting a live pipe process runs its sentinel at once.
      (let ((sentinel (and (process-live-p process)
                           (process-get process :sentinel))))
      (prog1 (nelisp-process-buffer-delete process)
          (emacs-cc-pipe-process-1--close process)
          (when sentinel (funcall sentinel process "finished\n")))))
     (t (let ((base (get name 'emacs-process-events--base)))
          (if base (apply base args)
            (signal 'void-function (list name))))))))

(defun emacs-cc-pipe-process-1--create-core-pipe (_next &rest args)
  "Create a pipe with the core owner, `nelisp-process-buffer-make'.
The first call loads the core unit, which then installs its own
`make-pipe-process' over this dispatcher."
  (apply #'nelisp-process-buffer-make args))

(defun emacs-cc-pipe-process-1--validate-make (original &rest args)
  "Call ORIGINAL (the core pipe constructor) after GNU's option checks.
The core file is loaded from the runtime, so its constructor is wrapped."
  (when (plist-member args :name)
    (unless (stringp (plist-get args :name))
      (signal 'error (list ":name value not a string"))))
  ;; GNU `make_process': a taken name becomes NAME<1>, NAME<2> ...
  (when (and (plist-get args :name) (fboundp 'emacs-process--unique-name))
    (setq args (plist-put (copy-sequence args) :name
                          (emacs-process--unique-name (plist-get args :name)))))
  (let ((process (apply original args)))
    ;; GNU creates a pipe process stopped when :stop is non-nil.
    (when (plist-get args :stop) (aset process 2 'stop))
    process))

(defun emacs-cc-pipe-process-1--user-plist-p (key)
  "Return non-nil when KEY belongs to the user's process plist.
The core channel keeps its own options under keyword keys."
  (not (and (symbolp key) (keywordp key))))

(defun emacs-cc-pipe-process-1--pipe-call (name process args)
  "Run public function NAME on core buffer pipe PROCESS with ARGS."
  (cond
   ((eq name 'process-plist)
    (nelisp-process-buffer-user-plist process))
   ((eq name 'set-process-plist)
    (let ((plist (aref process 4)) (kept nil))
      (while plist
        (unless (emacs-cc-pipe-process-1--user-plist-p (car plist))
          (setq kept (append kept (list (car plist) (cadr plist)))))
        (setq plist (cddr plist)))
      (aset process 4 (append kept (car args)))
      (car args)))
   ((eq name 'process-query-on-exit-flag)
    (not (process-get process :noquery)))
   ((eq name 'set-process-query-on-exit-flag)
    (process-put process :noquery (not (car args)))
    (car args))
   ((eq name 'process-coding-system)
    (let ((coding (process-get process :coding)))
      (cond ((consp coding) coding)
            (coding (cons coding coding))
            (t (cons 'utf-8-unix 'utf-8-unix)))))
   ((eq name 'process-send-string)
    (unless (stringp (car args))
      (signal 'wrong-type-argument (list 'stringp (car args))))
    nil)
   ((eq name 'process-send-region)
    (let ((start (car args)) (end (cadr args)))
      (when (and (markerp start) (not (marker-buffer start)))
        (error "Marker does not point anywhere"))
      (buffer-substring-no-properties start end)
      nil))
   ((eq name 'process-send-eof)
    ;; A pipe keeps its status; only the write side conceptually closes.
    process)))

(defun emacs-cc-pipe-process-1--pipe-around (name)
  "Return an :around advice serving core buffer pipes for public NAME.
Other processes continue to the previous definition; no public name is
defined here, so the core file stays the only owner of the pipe object."
  (lambda (original &rest args)
    (if (and args (emacs-cc-pipe-process-1--core-pipe-p (car args)))
        (emacs-cc-pipe-process-1--pipe-call name (car args) (cdr args))
      (apply original args))))

(defvar emacs-cc-pipe-process-1--advised nil
  "Public names already advised for core buffer pipes.")

(defun emacs-cc-pipe-process-1--advise-public (names)
  "Advise each fbound public name in NAMES once."
  (dolist (name names)
    (when (and (fboundp name) (fboundp 'advice-add)
               (not (memq name emacs-cc-pipe-process-1--advised)))
      (push name emacs-cc-pipe-process-1--advised)
      (advice-add name :around (emacs-cc-pipe-process-1--pipe-around name)))))

;; A pipe process gets operating-system descriptors only when somebody asks
;; for its write end, which in GNU is what `open_channel' of the module
;; interface returns (process.c open_channel_for_module).

(defvar emacs-cc-pipe-process-1--channels nil
  "Pipe processes with descriptors, as (READ-FD WRITE-FD PROCESS PENDING).
PENDING has the bytes of an incomplete character at the end of the input.")

(defun emacs-cc-pipe-process-1--open-channel (process)
  "Return a new descriptor whose output PROCESS receives."
  (unless (processp process)
    (signal 'wrong-type-argument (list 'processp process)))
  (unless (eq (process-type process) 'pipe)
    (signal 'wrong-type-argument (list 'pipe-process-p process)))
  (let ((channel (seq-find (lambda (entry) (eq (nth 2 entry) process))
                           emacs-cc-pipe-process-1--channels)))
    (unless channel
      (let ((pair (nl-ffi-malloc 8)))
        (unwind-protect
            (let ((status (syscall-direct 293 pair #x80000 0 0 0 0))) ; pipe2, O_CLOEXEC
              (when (< status 0)
                (signal 'file-error (list "Creating pipe" (- status))))
              (setq channel (list (ptr-read-u32 pair 0) (ptr-read-u32 pair 4)
                                  process ""))
              ;; Only the read end must not block: fcntl F_SETFL O_NONBLOCK.
              (syscall-direct 72 (car channel) 4 #x800 0 0 0)
              (push channel emacs-cc-pipe-process-1--channels))
          (nl-ffi-free pair))))
    ;; F_DUPFD_CLOEXEC, as emacs_dup.
    (let ((fd (syscall-direct 72 (nth 1 channel) 1030 0 0 0 0)))
      (when (< fd 0) (signal 'file-error (list "Duplicating file descriptor" (- fd))))
      fd)))

(defun emacs-cc-pipe-process-1--read (channel)
  "Deliver what CHANNEL's descriptor has to its process's filter."
  (let* ((process (nth 2 channel)) (size 4096) (buffer (nl-ffi-malloc size))
         (bytes nil) (count 1))
    (unwind-protect
        (while (> count 0)
          (setq count (syscall-direct 0 (car channel) buffer size 0 0 0))
          (when (> count 0) (push (ptr-read-bytes buffer count) bytes)))
      (nl-ffi-free buffer))
    (when bytes
      (let* ((coding (or (car (process-coding-system process)) 'utf-8-unix))
             (input (apply #'concat (nth 3 channel) (nreverse bytes)))
             (end (if (eq (coding-system-type coding) 'utf-8)
                      (emacs-cc-pipe-process-1--complete input) (length input)))
             (text (decode-coding-string (substring input 0 end) coding)))
        (setcar (nthcdr 3 channel) (substring input end))
        (unless (equal text "") (funcall (process-filter process) process text))
        t))))

(defun emacs-cc-pipe-process-1--complete (bytes)
  "Return the length of BYTES without an incomplete UTF-8 sequence at its end."
  (let* ((end (length bytes)) (start end) (byte nil))
    (while (and (> start 0) (< (- end start) 4)
                (progn (setq start (1- start) byte (aref bytes start))
                       (= (logand byte #xc0) #x80))))
    (if (and byte (< (- end start)
                     (cond ((< byte #xc0) 1) ((< byte #xe0) 2) ((< byte #xf0) 3) (t 4))))
        start
      end)))

(defun emacs-cc-pipe-process-1--dispatch (process just-this-one)
  "Read all pipe descriptors once, or only PROCESS's with JUST-THIS-ONE.
Return non-nil if PROCESS, or any process if PROCESS is nil, had input."
  (let ((any nil))
    (dolist (channel (copy-sequence emacs-cc-pipe-process-1--channels))
      (when (and (or (null just-this-one) (null process) (eq process (nth 2 channel)))
                 (not (eq (process-filter (nth 2 channel)) t))
                 (emacs-cc-pipe-process-1--read channel)
                 (or (null process) (eq process (nth 2 channel))))
        (setq any t)))
    any))

(defun emacs-cc-pipe-process-1--close (process)
  "Close PROCESS's descriptors."
  (dolist (channel emacs-cc-pipe-process-1--channels)
    (when (eq (nth 2 channel) process)
      (syscall-direct 3 (car channel) 0 0 0 0 0)
      (syscall-direct 3 (nth 1 channel) 0 0 0 0 0)
      (setq emacs-cc-pipe-process-1--channels
            (remq channel emacs-cc-pipe-process-1--channels)))))

;; The core file notifies a closing pipe itself; only the constructor
;; validation is advised here, once the core has loaded (lazily).
(defun emacs-cc-pipe-process-1--advise-core ()
  "Install the constructor validation on the core pipe maker, once."
  (when (and (fboundp 'advice-add) (featurep 'nelisp-process-buffer)
             (not (advice-member-p #'emacs-cc-pipe-process-1--validate-make
                                   'nelisp-process-buffer-make)))
    (advice-add 'nelisp-process-buffer-make :around
                #'emacs-cc-pipe-process-1--validate-make)))

(when (fboundp 'nelisp--repr)
  (let ((entry (assq 'nelisp-process-buffer after-load-alist)))
    (if entry
        (unless (memq #'emacs-cc-pipe-process-1--advise-core (cdr entry))
          (setcdr entry (cons #'emacs-cc-pipe-process-1--advise-core (cdr entry))))
      (push (list 'nelisp-process-buffer #'emacs-cc-pipe-process-1--advise-core)
            after-load-alist)))
  (when (featurep 'nelisp-process-buffer)
    (emacs-cc-pipe-process-1--advise-core)))

(defun emacs-cc-pipe-process-1--process-list (next)
  "Add live core buffer pipes to the list NEXT returns."
  (let ((list (funcall next)))
    (dolist (channel (and (boundp 'nelisp-process-buffer--channels)
                          nelisp-process-buffer--channels))
      (unless (memq channel list) (setq list (append list (list channel)))))
    list))

(defun emacs-cc-pipe-process-1--core-contact (_next process &optional key _no-block)
  "Read the contact of core buffer pipe PROCESS from its channel."
  (let ((contact (aref process 4)))
    (cond ((null key) t)
          ((eq key t) (copy-sequence contact))
          ((eq key :name) (aref process 1))
          (t (plist-get contact key)))))

(defun emacs-cc-pipe-process-1--process-mark (next process)
  "Return the persistent marker belonging to PROCESS.
NEXT continues with the previous owner for processes that are not events
vectors."
  (unless (processp process)
    (signal 'wrong-type-argument (list 'processp process)))
  (or (and (emacs-process--process-object-p process)
           (or (emacs-process--native-metadata process :output-marker)
               (progn
                 (emacs-process-builtins--initialize-command
                  process (emacs-process-process-command process))
                 (emacs-process--native-metadata process :output-marker))))
      ;; A process whose marker lives on the core plist (adapter-owned).
      (funcall next process)))

(defun emacs-cc-pipe-process-1--process-command (process)
  "Return PROCESS's original command, or nil for a pipe or network."
  (unless (processp process)
    (signal 'wrong-type-argument (list 'processp process)))
  (if (emacs-process--process-object-p process)
      (emacs-process-process-command process)
    nil))

(defun emacs-cc-pipe-process-1--default-filter (process text)
  "Insert TEXT at PROCESS's marker, leaving its live buffer current.
Preserve the buffer's point unless it follows the process marker."
  (unless (processp process)
    (signal 'wrong-type-argument (list 'processp process)))
  (unless (stringp text) (signal 'wrong-type-argument (list 'stringp text)))
  (let ((buffer (process-buffer process)) (marker (process-mark process)))
    (when (buffer-live-p buffer)
      ;; The primitive selects the process buffer even when called directly.
      ;; Callers needing restoration must save their current buffer.
      (set-buffer buffer)
      (let ((follow (= (point) (or (marker-position marker) (point-max))))
            (inhibit-read-only t))
        (save-restriction
          (widen)
          (save-excursion
            (goto-char (or (marker-position marker) (point-max)))
            (insert text)
            (when marker (set-marker marker (point) buffer)))
          (when follow (goto-char marker))))))
  nil)

(defun emacs-cc-pipe-process-1--accept-output
    (&optional process seconds millisec just-this-one)
  "Wait for real descriptor input and deliver it through process filters."
  (when (and process (not (processp process)))
    (signal 'wrong-type-argument (list 'processp process)))
  (unless (or (null seconds) (numberp seconds))
    (signal 'wrong-type-argument (list 'numberp seconds)))
  (unless (or (null millisec) (integerp millisec))
    (signal 'wrong-type-argument (list 'fixnump millisec)))
  (let* ((budget (and (or seconds millisec)
                      (max 0 (+ (or seconds 0) (/ (or millisec 0) 1000.0)))))
         (deadline (and budget (+ (float-time) budget)))
         (children (cond
                    ((and process (emacs-process--native-process-p process))
                     (list process))
                    ((or (null process) (null just-this-one))
                     (emacs-process--native-live-processes))))
         (waiting t) (any nil))
    (while (and waiting (not any))
      (let* ((fds (if (and process just-this-one)
                      (unless (emacs-process--process-object-p process)
                        (let ((fd (process-id-fd process)))
                          (and (>= fd 0)
                               (not (eq (process-status process) 'stop))
                               (not (eq (process-filter process) t)) (list fd))))
                    (emacs-process-events--all-fds)))
             (remaining (and deadline (max 0 (- deadline (float-time)))))
             (timeout (if remaining (truncate (* remaining 1000)) -1)))
        ;; Native subprocesses have their own descriptors and owner.  Poll
        ;; them between short event-loop waits instead of losing their output
        ;; when PROCESS is nil or another connection is selected.
        (when children
          (when (emacs-process--native-accept children)
            (when (or (null process) (memq process children)) (setq any t)))
          (setq timeout (if (< timeout 0) 10 (min timeout 10))))
        (dolist (entry (emacs-cc-pipe-process-1--poll fds (if any 0 timeout)))
          (let ((proc (emacs-process-events--lookup-by-fd (car entry))))
            (when proc
              (if (eq (emacs-process-events--get proc 3) 'network-server)
                  (when (emacs-process-events--accept-child proc)
                    (unless process (setq any t)))
                (when (emacs-process-events--read-and-dispatch proc)
                  (when (or (null process) (eq process proc)) (setq any t)))))))
        (when children
          (when (emacs-process--native-accept children)
            (when (or (null process) (memq process children)) (setq any t))))
        (setq waiting (and (or fds children)
                           (or (null deadline) (< (float-time) deadline))
                           (or (null process)
                               (memq (process-status process)
                                     '(run open listen connect stop)))))))
    any))

(unless (fboundp 'process-contact)
  (defun process-contact (process &optional key no-block)
    "Return PROCESS's contact information or its field KEY."
    (emacs-cc-pipe-process-1--process-contact nil process key no-block)))

(unless (fboundp 'process-mark)
  (defun process-mark (process)
    "Return PROCESS's output marker."
    (emacs-cc-pipe-process-1--process-mark nil process)))

;; Only the NeLisp runtime replaces existing owners; GNU keeps its subrs.
;; Capture each delegate once so reloading this unit cannot capture itself.
(when (fboundp 'nelisp--repr)
  (unless (fboundp 'emacs-cc-pipe-process-1--original-process-command)
    (fset 'emacs-cc-pipe-process-1--original-process-command
          (symbol-function 'process-command)))
  (unless (fboundp 'emacs-cc-pipe-process-1--original-default-filter)
    (fset 'emacs-cc-pipe-process-1--original-default-filter
          (symbol-function 'internal-default-process-filter)))
  ;; The names that several layers extend are installed once, by the single
  ;; dispatcher in emacs-process-events.el; register this unit's handlers.
  (when (fboundp 'emacs-process-events-register-handler)
    (emacs-process-events-register-handler
     'process-contact nil #'emacs-cc-pipe-process-1--process-contact)
    (emacs-process-events-register-handler
     'process-contact #'emacs-cc-pipe-process-1--core-pipe-p
     #'emacs-cc-pipe-process-1--core-contact)
    (emacs-process-events-register-handler
     'make-pipe-process nil #'emacs-cc-pipe-process-1--create-core-pipe)
    (emacs-process-events-register-handler
     'process-list nil #'emacs-cc-pipe-process-1--process-list)
    (emacs-process-events-register-handler
     'process-mark nil #'emacs-cc-pipe-process-1--process-mark))
  (emacs-cc-pipe-process-1--advise-public
   (list 'process-plist 'set-process-plist 'process-query-on-exit-flag
         'set-process-query-on-exit-flag 'process-coding-system
         'process-send-string 'process-send-region 'process-send-eof))
  ;; `accept-process-output' is owned by emacs-process-builtins' shared wait.
  (dolist (entry '((get-process . emacs-cc-pipe-process-1--get-process)
                   (process-command . emacs-cc-pipe-process-1--process-command)
                   (internal-default-process-filter
                    . emacs-cc-pipe-process-1--default-filter)))
    (fset (car entry) (symbol-function (cdr entry)))))

(provide 'emacs-cc-pipe-process-1)
;;; emacs-cc-pipe-process-1.el ends here
