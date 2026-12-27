;;; emacs-process-builtins.el --- Process bridges  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track I (2026-05-03) — Layer 2.
;;
;; Bridges the Emacs unprefixed process API to the substrate in
;; `emacs-process.el'.  Function definitions use a host-aware install
;; gate: host Emacs keeps its C builtins, while standalone NeLisp
;; overwrites bootstrap stubs with the pure-Elisp process substrate.
;; Variables are still gated on `unless (boundp ...)' so host-owned
;; special variables win.
;;
;; Bridged today:
;;   - call-process / call-process-region / process-file
;;   - start-process / start-file-process / make-process
;;   - processp / process-list / process-status /
;;     process-exit-status / process-buffer / process-name
;;   - process-send-string / process-send-eof / delete-process
;;   - shell-command / shell-command-to-string
;;   - shell-file-name / shell-command-switch
;;
;; Deferred:
;;   - filter / sentinel callbacks
;;   - process-coding-system handling
;;   - network processes

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- process primitives are backed by the nemacs process/event-loop bridge.
;;; Code:

(require 'emacs-process)

;;;; --- function bridges ----------------------------------------------

(defun emacs-process-builtins--install-function-p (symbol)
  "Return non-nil when SYMBOL should be installed as an unprefixed bridge.
In standalone mode the definition being replaced is remembered first,
so bridges can still reach the substrate's own primitive (Doc 213)."
  (let ((standalone (and (fboundp 'emacs-standalone-mode-p)
                         (emacs-standalone-mode-p))))
    ;; Remember the core definition on every NeLisp runtime, not only when
    ;; `emacs-standalone-mode-p' is set: the core process adapter owns the
    ;; processes it creates and bridges must hand those back to it.
    (when (or standalone (fboundp 'nelisp--repr))
      (emacs-process-remember-substrate-primitive symbol))
    ;; The core buffer-pipe file owns these names and dispatches to the
    ;; handlers emacs-process-events.el registers; never alias over it.
    (and (not (and (memq symbol '(processp process-status process-exit-status
                                  process-buffer set-process-buffer
                                  process-mark process-get process-put
                                  make-pipe-process))
                   (fboundp 'nelisp-process-kind-register)))
         (or standalone
             (not (boundp 'emacs-version))
             (not (fboundp symbol))))))

(defun emacs-process-builtins--check-string (value)
  "Require VALUE to be a string, using the public Emacs error predicate."
  (unless (stringp value)
    (signal 'wrong-type-argument (list 'stringp value))))

(defun emacs-process-builtins-check-call-arguments (program infile destination args)
  "Validate the string arguments to synchronous program execution."
  (emacs-process-builtins--check-string program)
  (when infile
    (emacs-process-builtins--check-string infile))
  (dolist (arg args)
    (emacs-process-builtins--check-string arg))
  (let ((output (if (consp destination) (car destination) destination))
        (stderr (and (consp destination) (consp (cdr destination))
                     (car (cdr destination)))))
    (when (eq output :file)
      ;; A lone (:file NAME) names both streams' file.
      (setq output (car (cdr destination)) stderr nil))
    (when (and (consp output) (eq (car output) :file))
      (setq output (car (cdr output))))
    (unless (or (null output) (eq output t) (integerp output)
                (bufferp output))
      (emacs-process-builtins--check-string output))
    (unless (or (null stderr) (eq stderr t))
      (emacs-process-builtins--check-string stderr))))

(defun emacs-process-builtins--region-position (position)
  "Return POSITION as an integer, checking marker and integer arguments."
  (cond ((integerp position) position)
        ((markerp position)
         (or (marker-position position)
             (error "Marker does not point anywhere")))
        (t (signal 'wrong-type-argument
                   (list 'integer-or-marker-p position)))))

(defun emacs-process-builtins--pipe-p (process)
  "Recognize the standalone prelude's pipe connection representation."
  (and (vectorp process) (= (length process) 7)
       (eq (aref process 0) 'pipe-process)))

(defun emacs-process-builtins--resolve-process (process)
  "Resolve PROCESS as a process, process name, buffer, or buffer name."
  (cond
   ((or (processp process) (emacs-process-builtins--pipe-p process)) process)
   ((or (null process) (bufferp process) (stringp process))
    (or (and (stringp process) (get-process process))
        (let ((buffer (cond ((null process) (current-buffer))
                            ((bufferp process) process)
                            (t (get-buffer process)))))
          (unless buffer
            (error "Process %s does not exist" process))
          (or (catch 'found
                (dolist (candidate (process-list))
                  (when (eq (process-buffer candidate) buffer)
                    (throw 'found candidate))))
              (error "Buffer %s has no process" (buffer-name buffer))))))
   (t (signal 'wrong-type-argument (list 'processp process)))))

(defun emacs-process-builtins--initialize-command (process command
                                                          &optional factory-properties)
  "Retain the requested COMMAND and the initial output marker for PROCESS."
  (when (emacs-process--process-object-p process)
    ;; A core constructor may return a native object before the facade has
    ;; adopted its factory properties. Seed only absent private keys, before
    ;; command metadata causes this layer to own the process.
    (let ((cell (emacs-process--native-metadata-cell process)))
      (dolist (key '(:buffer :filter :sentinel))
        (when (and factory-properties
                   (plist-member factory-properties key)
                   (not (and cell (plist-member (cdr cell) key))))
          (let ((value (plist-get factory-properties key)))
            (when (eq key :buffer)
              (setq value (emacs-process--fallback-buffer value)))
            (emacs-process--native-set-metadata process key value))
          (setq cell (emacs-process--native-metadata-cell process)))))
    (emacs-process--native-set-metadata process :command command)
    (let ((marker (make-marker)) (buffer (process-buffer process)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-marker marker (point-max) buffer)))
      (emacs-process--native-set-metadata process :output-marker marker)))
  process)

(when (emacs-process-builtins--install-function-p 'call-process)
  (defun call-process (&rest arguments)
  "Run PROGRAM synchronously with INFILE, DESTINATION, DISPLAY and ARGS."
  (unless arguments
    (signal 'wrong-number-of-arguments (list 'call-process 0)))
  (let ((program (nth 0 arguments))
        (infile (nth 1 arguments))
        (destination (nth 2 arguments))
        (display (nth 3 arguments))
        (args (nthcdr 4 arguments)))
    (emacs-process-builtins-check-call-arguments program infile destination args)
    (apply #'emacs-process-call-process program infile destination display args))))

(when (emacs-process-builtins--install-function-p 'call-process-region)
  (defun call-process-region (&rest arguments)
  "Run PROGRAM with input from START..END, or the string START."
  (unless (>= (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list 'call-process-region (length arguments))))
  (let ((start (nth 0 arguments))
        (end (nth 1 arguments))
        (program (nth 2 arguments))
        (delete (nth 3 arguments))
        (buffer (nth 4 arguments))
        (display (nth 5 arguments))
        (args (nthcdr 6 arguments)))
    (let (size)
      (cond
       ((stringp start) (setq size (length start)))
       ((null start) (setq size (- (point-max) (point-min))))
       (t
        (let ((begin (emacs-process-builtins--region-position start))
              (finish (emacs-process-builtins--region-position end)))
          (unless (and (<= (point-min) begin) (<= begin (point-max))
                       (<= (point-min) finish) (<= finish (point-max)))
            (signal 'args-out-of-range (list (current-buffer) begin finish)))
          (setq size (abs (- finish begin))))))
      (when (and (> size 0) (not (stringp program)))
        (error "Invalid argument 3 of operation ‘call-process-region’"))
      (emacs-process-builtins-check-call-arguments program nil buffer args)
      (apply #'emacs-process-call-process-region
             start end program delete buffer display args)))))

(when (emacs-process-builtins--install-function-p 'process-file)
  (defalias 'process-file #'emacs-process-process-file))

(when (emacs-process-builtins--install-function-p 'start-process)
  (defun start-process (name buffer program &rest args)
    "Start PROGRAM with ARGS and retain its original command spelling."
    ;; Same order as GNU `make-process': buffer, name, command.
    (unless (or (null buffer) (stringp buffer) (bufferp buffer))
      (signal 'wrong-type-argument (list 'stringp buffer)))
    (unless (stringp name)
      (error ":name value not a string"))
    (unless (or (null program) (stringp program))
      (signal 'wrong-type-argument (list 'stringp program)))
    (emacs-process-builtins--initialize-command
     (apply #'emacs-process-start-process name buffer program args)
     (cons program args) (list :buffer buffer))))

(when (emacs-process-builtins--install-function-p 'start-file-process)
  (defun start-file-process (name buffer program &rest args)
    "Start PROGRAM with ARGS, allowing file name handlers."
    (emacs-process-builtins--initialize-command
     (apply #'emacs-process-start-file-process name buffer program args)
     (cons program args))))

(when (emacs-process-builtins--install-function-p 'make-process)
  (defun make-process (&rest args)
    "Create a subprocess described by the keyword options in ARGS."
    (let* ((command (plist-get args :command))
           (program (car-safe command)))
      (when args
        (unless (plist-member args :name)
          (error "Missing :name keyword parameter"))
        (unless (stringp (plist-get args :name))
          (error ":name value not a string")))
      (when (and (stringp program)
                 (not (emacs-process--program-name-absolute-p program)))
        (setq args (plist-put (copy-sequence args) :command
                              (cons (emacs-process--resolve-required-program program)
                                    (cdr command)))))
      (let ((process (emacs-process-builtins--initialize-command
                      (apply #'emacs-process-make-process args) command args)))
        (when (plist-get args :noquery)
          (set-process-query-on-exit-flag process nil))
        process)))
  ;; The facade passes the directory straight to its POSIX spawn provider.
  ;; Prevent the adapter wrapper below from adding a second chdir via sh.
  (put 'make-process 'emacs-process-builtins--core (symbol-function 'make-process)))

;; Where the core process adapter owns `make-process' (this layer's own is not
;; installed), keep the core object and only record the original command on
;; its plist so `process-command' answers it.  No state of our own.  The core
;; spawns in the parent's cwd, so the child is started in `default-directory'
;; through the same argv-only wrapper `call-process' uses (GNU runs every
;; subprocess there; vc and magit let-bind it to the repository).
(when (and (fboundp 'nelisp--repr)
           (not (get 'make-process 'emacs-process-builtins--core))
           (not (eq (symbol-function 'make-process)
                    (symbol-function 'emacs-process-make-process))))
  (let ((core (symbol-function 'make-process)))
    (put 'make-process 'emacs-process-builtins--core core)
    (unless (and (symbolp core) (string-prefix-p "emacs-process-" (symbol-name core)))
      (fset 'make-process
            (lambda (&rest args)
              (when (plist-member args :coding)
                (let ((coding (plist-get args :coding)))
                  (check-coding-system (if (consp coding) (car coding) coding))
                  (check-coding-system (if (consp coding) (cdr coding) coding))))
              (let* ((command (plist-get args :command))
                     (program (car-safe command))
                     (process
                      (progn
                        ;; GNU process.c create_process: a relative program
                        ;; name is searched in `exec-path' before anything
                        ;; is spawned, and a miss signals `file-missing'
                        ;; (ielm falls back from hexl to cat on it).  The
                        ;; core used to spawn anyway and report exit 127.
                        (when (and (stringp program)
                                   (not (emacs-process--program-name-absolute-p
                                         program))
                                   (not (executable-find program)))
                          (signal 'file-missing
                                  (list "Searching for program"
                                        "No such file or directory" program)))
                       (apply core
                             (if (consp command)
                                 (plist-put
                                  (copy-sequence args) :command
                                  (emacs-process--cwd-command
                                   (cons (emacs-process--resolve-program (car command))
                                         (cdr command))))
                               args)))))
                (when (and (processp process) (plist-get args :command)
                           (emacs-process--native-process-p process))
                  (emacs-process-builtins--initialize-command
                   process (plist-get args :command) args))
                (when (and (processp process) (plist-member args :filter))
                  (set-process-filter process (plist-get args :filter)))
                (when (and (processp process) (plist-member args :sentinel))
                  (set-process-sentinel process (plist-get args :sentinel)))
                process))))))

(when (emacs-process-builtins--install-function-p 'processp)
  (defalias 'processp #'emacs-process-processp))

(when (emacs-process-builtins--install-function-p 'process-list)
  (defalias 'process-list #'emacs-process-process-list))

(when (emacs-process-builtins--install-function-p 'process-status)
  (defalias 'process-status #'emacs-process-process-status))

(when (emacs-process-builtins--install-function-p 'process-exit-status)
  (defalias 'process-exit-status #'emacs-process-process-exit-status))

(when (emacs-process-builtins--install-function-p 'process-buffer)
  (defalias 'process-buffer #'emacs-process-process-buffer))

(when (emacs-process-builtins--install-function-p 'process-name)
  (defalias 'process-name #'emacs-process-process-name))

(when (emacs-process-builtins--install-function-p 'process-command)
  (defalias 'process-command #'emacs-process-process-command))

(when (emacs-process-builtins--install-function-p 'process-id)
  (defalias 'process-id #'emacs-process-process-id))

(when (emacs-process-builtins--install-function-p 'process-mark)
  (defalias 'process-mark #'emacs-process-process-mark))

(when (emacs-process-builtins--install-function-p 'set-process-filter)
  (defalias 'set-process-filter #'emacs-process-set-process-filter))

(when (emacs-process-builtins--install-function-p 'set-process-sentinel)
  (defalias 'set-process-sentinel #'emacs-process-set-process-sentinel))

(when (emacs-process-builtins--install-function-p 'accept-process-output)
  (defalias 'accept-process-output #'emacs-process-accept-process-output))

(defun emacs-process-builtins-install-shared-wait ()
  "Keep the standalone process wait shim after late C-core pipe setup."
  (when (fboundp 'nelisp--write-stdout-bytes)
    (defalias 'accept-process-output #'emacs-process-accept-process-output)))

;; The pipe unit owns object/contact APIs and loads late in the C-core bundle.
;; Its provide hook preserves that ownership while selecting the shared wait.
(when (fboundp 'nelisp--write-stdout-bytes)
  (let ((entry (assq 'emacs-cc-pipe-process-1 after-load-alist)))
    (if entry
        (unless (memq #'emacs-process-builtins-install-shared-wait (cdr entry))
          (setcdr entry (cons #'emacs-process-builtins-install-shared-wait (cdr entry))))
      (push (list 'emacs-cc-pipe-process-1 #'emacs-process-builtins-install-shared-wait)
            after-load-alist)))
  (when (featurep 'emacs-cc-pipe-process-1)
    (emacs-process-builtins-install-shared-wait)))

(when (emacs-process-builtins--install-function-p 'signal-process)
  (defalias 'signal-process #'emacs-process-signal-process))

(when (emacs-process-builtins--install-function-p 'kill-process)
  (defun kill-process (&optional process current-group)
    "Send SIGKILL to PROCESS, optionally addressing CURRENT-GROUP."
    (setq process (emacs-process-builtins--resolve-process process))
    (when (or (emacs-process-builtins--pipe-p process)
              (emacs-process--network-process-p process))
      (error "Process %s is not a subprocess"
             (if (emacs-process-builtins--pipe-p process)
                 (aref process 1)
               (process-name process))))
    (unless (memq (process-status process) '(run stop))
      (error "Process %s is not active" (process-name process)))
    (if (and (emacs-process--native-process-p process)
             (fboundp 'emacs-process-posix--available-p)
             (emacs-process-posix--available-p))
        (emacs-process-send-control-signal process 'KILL current-group)
      (emacs-process-signal-process process 'KILL))
    process))

(when (emacs-process-builtins--install-function-p 'process-send-string)
  (defalias 'process-send-string #'emacs-process-process-send-string))

(when (emacs-process-builtins--install-function-p 'process-send-eof)
  (defun process-send-eof (&optional process)
    "Close PROCESS's outgoing stream and return the process."
    (setq process (emacs-process-builtins--resolve-process process))
    (emacs-process-process-send-eof process)
    process))

(when (emacs-process-builtins--install-function-p 'delete-process)
  (defalias 'delete-process #'emacs-process-delete-process))

(when (emacs-process-builtins--install-function-p 'shell-command)
  (defalias 'shell-command #'emacs-process-shell-command))

(when (emacs-process-builtins--install-function-p 'shell-command-to-string)
  (defalias 'shell-command-to-string
    #'emacs-process-shell-command-to-string))

;;;; --- variable bridges ----------------------------------------------

(unless (boundp 'shell-file-name)
  (defvar shell-file-name (emacs-process-resolve-shell-file-name)
    "Track I bridge: path to the shell used by `shell-command'."))

(unless (boundp 'shell-command-switch)
  (defvar shell-command-switch "-c"
    "Track I bridge: the shell flag that invokes a single command."))

(unless (boundp 'explicit-shell-file-name)
  (defvar explicit-shell-file-name nil
    "The explicitly requested inferior shell, or nil for the default shell."))


;;;; --- A19 follow-up: filter/sentinel getters + plist/buffer/query/region --
(when (emacs-process-builtins--install-function-p 'process-filter)
  (defalias 'process-filter #'emacs-process-process-filter))
(when (emacs-process-builtins--install-function-p 'process-sentinel)
  (defalias 'process-sentinel #'emacs-process-process-sentinel))
(when (emacs-process-builtins--install-function-p 'set-process-buffer)
  (defalias 'set-process-buffer #'emacs-process-set-process-buffer))
(when (emacs-process-builtins--install-function-p 'process-plist)
  (defalias 'process-plist #'emacs-process-process-plist))
(when (emacs-process-builtins--install-function-p 'set-process-plist)
  (defalias 'set-process-plist #'emacs-process-set-process-plist))
(when (emacs-process-builtins--install-function-p 'process-query-on-exit-flag)
  (defalias 'process-query-on-exit-flag
    #'emacs-process-process-query-on-exit-flag))
(when (emacs-process-builtins--install-function-p 'set-process-query-on-exit-flag)
  (defalias 'set-process-query-on-exit-flag
    #'emacs-process-set-process-query-on-exit-flag))
(when (emacs-process-builtins--install-function-p 'process-send-region)
  (defalias 'process-send-region #'emacs-process-process-send-region))

(defun emacs-process-builtins--partition-arity-advice (original &rest arguments)
  "Restore GNU wrong-arity data around the staged partition helper."
  (unless (<= 2 (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list (cons 2 3) (length arguments))))
  (apply original arguments))
(when (and (fboundp 'advice-add)
           (fboundp 'multiple-command-partition-arguments)
           (not (and (fboundp 'advice-member-p)
                     (advice-member-p
                      #'emacs-process-builtins--partition-arity-advice
                      'multiple-command-partition-arguments))))
  (advice-add 'multiple-command-partition-arguments :around
              #'emacs-process-builtins--partition-arity-advice))
(defun emacs-process-builtins--process-file-shell-command-arity-advice
    (original &rest arguments)
  "Restore GNU arity data for the staged process-file-shell-command."
  (unless arguments
    (signal 'wrong-number-of-arguments
            (list (cons 1 4) (length arguments))))
  (apply original arguments))
(when (and (fboundp 'advice-add)
           (fboundp 'process-file-shell-command)
           (not (and (fboundp 'advice-member-p)
                     (advice-member-p
                      #'emacs-process-builtins--process-file-shell-command-arity-advice
                      'process-file-shell-command))))
  (advice-add 'process-file-shell-command :around
              #'emacs-process-builtins--process-file-shell-command-arity-advice))
(defun emacs-process-builtins--call-shell-region-arity-advice
    (original &rest arguments)
  "Restore GNU arity data for staged `call-shell-region'."
  (unless (<= 3 (length arguments) 5)
    (signal 'wrong-number-of-arguments
            (list (cons 3 5) (length arguments))))
  (apply original arguments))
(when (and (fboundp 'advice-add)
           (fboundp 'call-shell-region)
           (not (and (fboundp 'advice-member-p)
                     (advice-member-p
                      #'emacs-process-builtins--call-shell-region-arity-advice
                      'call-shell-region))))
  (advice-add 'call-shell-region :around
              #'emacs-process-builtins--call-shell-region-arity-advice))
(defvar emacs-process-builtins--original-start-process-shell-command
  (and (fboundp 'start-process-shell-command)
       (symbol-function 'start-process-shell-command)))
(defun start-process-shell-command (&rest arguments)
  "Start a program in a subprocess.  Return the process object for it."
  (unless (= (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list '(3 . 3) (length arguments))))
  (apply emacs-process-builtins--original-start-process-shell-command arguments))

(defvar emacs-process-builtins--original-start-file-process
  (and (fboundp 'start-file-process)
       (symbol-function 'start-file-process)))
(defun start-file-process (&rest arguments)
  "Start PROGRAM with ARGS, allowing file name handlers."
  (when (< (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list '(3 . 3) (length arguments))))
  (apply emacs-process-builtins--original-start-file-process arguments))

(defvar emacs-process-builtins--original-start-file-process-shell-command
  (and (fboundp 'start-file-process-shell-command)
       (symbol-function 'start-file-process-shell-command)))
(defun start-file-process-shell-command (&rest arguments)
  "Start a program in a subprocess.
Similar to `start-process-shell-command', but calls `start-file-process'."
  (unless (= (length arguments) 3)
    (signal 'wrong-number-of-arguments
            (list '(3 . 3) (length arguments))))
  (apply emacs-process-builtins--original-start-file-process-shell-command arguments))

(provide 'emacs-process-builtins)




;;; emacs-process-builtins.el ends here
