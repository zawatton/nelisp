;;; emacs-special-buffers.el --- Scratch/messages/warnings buffers  -*- lexical-binding: t; -*-

;;; Commentary:

;; Runtime-level special buffer semantics shared by TUI/batch and GUI bridge
;; adapters.  The core path uses the normal NeLisp buffer substrate; adapters
;; may register a backend when their buffer state is serialized elsewhere.

;; Shim audit 2026-09-29: intentionally shadows native NeLisp definitions -- message/warn write to the nemacs special buffers.
;;; Code:

(require 'emacs-buffer-builtins)
(require 'emacs-buffer)

(defconst emacs-special-buffers-scratch-name "*scratch*")
(defconst emacs-special-buffers-messages-name "*Messages*")
(defconst emacs-special-buffers-warnings-name "*Warnings*")

(defvar messages-buffer-name emacs-special-buffers-messages-name
  "Name of the buffer used for `message' history in this substrate.")

(defvar message-log-max t
  "Maximum number of lines kept in `messages-buffer-name'.
Nil disables logging; t keeps all lines; an integer keeps that many newest
lines.")

(defconst emacs-special-buffers-scratch-initial-message
  ";; This buffer is for text that is not saved, and for Lisp evaluation.\n;; To create a file, visit it with C-x C-f and enter text in its buffer.\n\n")

(defvar emacs-special-buffers-backend nil
  "Plist backend for adapters with non-core buffer storage.
Supported keys:
`:ensure' function NAME -> buffer creation side effects.
`:append' function NAME TEXT -> append side effects.
`:switch' function NAME -> display/switch side effects.")

(defun emacs-special-buffers-register-backend (&rest backend)
  "Install BACKEND plist for adapter-owned special buffer storage."
  (setq emacs-special-buffers-backend backend))

(defun emacs-special-buffers-special-buffer-p (name)
  "Return non-nil when NAME is one of the standard special buffers."
  (member name (list emacs-special-buffers-scratch-name
                     messages-buffer-name
                     emacs-special-buffers-messages-name
                     emacs-special-buffers-warnings-name)))

(defun emacs-special-buffers-default-text (name)
  "Return initial text for special buffer NAME."
  (if (equal name emacs-special-buffers-scratch-name)
      emacs-special-buffers-scratch-initial-message
    ""))

(defun emacs-special-buffers-read-only-p (name)
  "Return non-nil when special buffer NAME should be read-only by default."
  (not (equal name emacs-special-buffers-scratch-name)))

(defun emacs-special-buffers--backend-call (key &rest args)
  "Call backend function KEY with ARGS when installed."
  (let* ((name (car args))
         (standard-name
          (member name (list emacs-special-buffers-scratch-name
                             emacs-special-buffers-messages-name
                             emacs-special-buffers-warnings-name)))
         (fn (plist-get emacs-special-buffers-backend key)))
    ;; The GUI file bridge serializes its three standard buffers by using
    ;; their names as path components.  A customized `messages-buffer-name'
    ;; is an ordinary Emacs buffer name and may contain path separators, so
    ;; keep it in the regular buffer substrate instead of passing it through
    ;; that transport.
    (and fn
         (or standard-name (not (equal name messages-buffer-name)))
         (apply fn args))))

(defun emacs-special-buffers--core-buffer-substrate-p ()
  "Return non-nil when special buffers should use NeLisp core buffers."
  (and (emacs-special-buffers--standalone-p)
       (fboundp 'nelisp-ec-generate-new-buffer)
       (fboundp 'nelisp-ec-buffer-string)))

(defun emacs-special-buffers--find-buffer (name)
  "Return buffer named NAME, or nil."
  (cond
   ((and (emacs-special-buffers--core-buffer-substrate-p)
         (boundp 'nelisp-ec--buffers)
         (assoc name nelisp-ec--buffers))
    (cdr (assoc name nelisp-ec--buffers)))
   ((fboundp 'get-buffer)
    (get-buffer name))
   (t nil)))

(defun emacs-special-buffers--ensure-core-buffer (name)
  "Ensure special buffer NAME exists in the core buffer substrate.
Dispatch on the type of an already-existing buffer when one is found,
rather than trusting `emacs-special-buffers--core-buffer-substrate-p'
alone: that predicate only says an `nelisp-ec-*' substrate is AVAILABLE,
not that a particular NAME already visited by `emacs-special-buffers--
find-buffer' was created through it.  NeLisp's own native `message'
primitive can create NAME (e.g. \"*Messages*\") as a genuine native
buffer before this file's `nelisp-ec-generate-new-buffer' ever runs, and
`--find-buffer' hands that native buffer straight back via its
`get-buffer' fallback.  Calling `nelisp-ec-with-current-buffer' on a
native buffer object then failed with `wrong-type-argument' on
`nelisp-ec-buffer-p' (caught via the S6.4 usable-progress smoke:
`save-buffer' calling `message', which touches \"*Messages*\", right
after a successful file write).  See the same per-buffer type check
`emacs-special-buffers-append-to-buffer' already does below."
  (unless (emacs-special-buffers-special-buffer-p name)
    (signal 'wrong-type-argument (list 'emacs-special-buffer-name name)))
  (let* ((existing (emacs-special-buffers--find-buffer name))
         (use-nelisp-ec
          (if existing
              (and (fboundp 'nelisp-ec-buffer-p) (nelisp-ec-buffer-p existing))
            (and (emacs-special-buffers--core-buffer-substrate-p)
                 (or (not (equal name messages-buffer-name))
                     (equal name emacs-special-buffers-messages-name))))))
  (if use-nelisp-ec
      (let ((buf (or existing
                     (nelisp-ec-generate-new-buffer name))))
        (nelisp-ec-with-current-buffer buf
          (when (and (equal (nelisp-ec-buffer-string) "")
                     (not (equal (emacs-special-buffers-default-text name) "")))
            (nelisp-ec-insert (emacs-special-buffers-default-text name)))
          (when (boundp 'buffer-read-only)
            (setq buffer-read-only
                  (emacs-special-buffers-read-only-p name)))
          (when (and (not existing) (equal name messages-buffer-name))
            (buffer-disable-undo))
          (when (fboundp 'emacs-buffer-set-buffer-modified-p)
            (emacs-buffer-set-buffer-modified-p nil buf)))
        buf)
    (let ((buf (or existing
                   (get-buffer-create name))))
      (with-current-buffer buf
        (when (and (equal (buffer-string) "")
                   (not (equal (emacs-special-buffers-default-text name) "")))
          (insert (emacs-special-buffers-default-text name)))
        (when (boundp 'buffer-read-only)
          (setq buffer-read-only
                (emacs-special-buffers-read-only-p name)))
        (when (and (not existing) (equal name messages-buffer-name))
          (setq-local buffer-undo-list t))
        (when (fboundp 'set-buffer-modified-p)
          (set-buffer-modified-p nil)))
      buf))))

(defun emacs-special-buffers-ensure-buffer (name)
  "Ensure special buffer NAME exists and return it when possible."
  (or (emacs-special-buffers--backend-call :ensure name)
      (emacs-special-buffers--ensure-core-buffer name)))

(defun emacs-special-buffers--buffer-for-log (name)
  "Return the buffer to append messages to, creating it if NAME has none.
As xdisp.c message_dolog, an existing buffer keeps its read-only state."
  (let ((existing (emacs-special-buffers--find-buffer name)))
    (if (and existing (buffer-live-p existing))
        existing
      (emacs-special-buffers-ensure-buffer name))))

(defun emacs-special-buffers-ensure-standard-buffers ()
  "Ensure the standard scratch/messages/warnings buffers exist."
  (dolist (name (list emacs-special-buffers-scratch-name
                      emacs-special-buffers-messages-name
                      emacs-special-buffers-warnings-name))
    (emacs-special-buffers-ensure-buffer name))
  t)

(defun emacs-special-buffers-display-plan (name &optional message)
  "Ensure special buffer NAME and return a frontend-neutral display plan.
The result contains `:status', `:buffer', `:buffer-name',
`:scroll-offset', and `:message'.  MESSAGE defaults to NAME."
  (let ((buffer (emacs-special-buffers-ensure-buffer name)))
    (list :status 'ok
          :buffer buffer
          :buffer-name name
          :scroll-offset 0
          :message (or message name))))

(defun emacs-special-buffers-append-to-buffer (name text)
  "Append TEXT to special buffer NAME."
  (or (emacs-special-buffers--backend-call :append name text)
      (let ((buf (emacs-special-buffers--buffer-for-log name))
            (message-log (equal name messages-buffer-name)))
        (if (and (fboundp 'nelisp-ec-buffer-p)
                 (nelisp-ec-buffer-p buf))
            (nelisp-ec-with-current-buffer buf
              (let ((was-read-only (and (boundp 'buffer-read-only)
                                        buffer-read-only)))
                (when (and message-log (not (eq buffer-undo-list t)))
                  (buffer-disable-undo))
                (when (boundp 'buffer-read-only)
                  (setq buffer-read-only nil))
                (nelisp-ec-goto-char (nelisp-ec-point-max))
                (nelisp-ec-insert text)
                (when (boundp 'buffer-read-only)
                  (setq buffer-read-only was-read-only))
                (when (fboundp 'emacs-buffer-set-buffer-modified-p)
                  (emacs-buffer-set-buffer-modified-p nil buf))))
          (with-current-buffer buf
            (let ((was-read-only (and (boundp 'buffer-read-only)
                                      buffer-read-only)))
              ;; GNU message_dolog disables undo on every log write,
              ;; including in an existing buffer with undo re-enabled.
              (when (and message-log (not (eq buffer-undo-list t)))
                (buffer-disable-undo))
              (when (boundp 'buffer-read-only)
                (setq buffer-read-only nil))
              (goto-char (point-max))
              (insert text)
              (when (boundp 'buffer-read-only)
                (setq buffer-read-only was-read-only))
              (when (fboundp 'set-buffer-modified-p)
                (set-buffer-modified-p nil)))))
        buf)))

(defun emacs-special-buffers--split-lines-preserve (text)
  "Split TEXT into lines, keeping non-empty trailing content semantics."
  (let ((start 0)
        lines)
    (while (string-match "\n" text start)
      (setq lines (cons (substring text start (match-end 0)) lines))
      (setq start (match-end 0)))
    (when (< start (length text))
      (setq lines (cons (substring text start) lines)))
    (nreverse lines)))

(defun emacs-special-buffers--last-n-lines (text max-lines)
  "Return TEXT trimmed to its newest MAX-LINES lines."
  (if (or (not (integerp max-lines)) (< max-lines 0))
      text
    (let* ((lines (emacs-special-buffers--split-lines-preserve text))
           (drop (- (length lines) max-lines)))
      (while (> drop 0)
        (setq lines (cdr lines))
        (setq drop (1- drop)))
      (apply #'concat lines))))

(defun emacs-special-buffers--replace-buffer-text (buffer text)
  "Replace BUFFER contents with TEXT."
  (if (and (fboundp 'nelisp-ec-buffer-p)
           (nelisp-ec-buffer-p buffer))
      (nelisp-ec-with-current-buffer buffer
        (when (fboundp 'nelisp-ec-erase-buffer)
          (nelisp-ec-erase-buffer))
        (when (and (fboundp 'nelisp-ec-insert)
                   (> (length text) 0))
          (nelisp-ec-insert text))
        (when (fboundp 'emacs-buffer-set-buffer-modified-p)
          (emacs-buffer-set-buffer-modified-p nil buffer)))
    (with-current-buffer buffer
      (let ((was-read-only (and (boundp 'buffer-read-only)
                                buffer-read-only)))
        (when (boundp 'buffer-read-only)
          (setq buffer-read-only nil))
        (erase-buffer)
        (insert text)
        (when (boundp 'buffer-read-only)
          (setq buffer-read-only was-read-only))
        (when (fboundp 'set-buffer-modified-p)
          (set-buffer-modified-p nil))))))

(defun emacs-special-buffers--buffer-string (buffer)
  "Return BUFFER contents through the active buffer substrate."
  (if (and (fboundp 'nelisp-ec-buffer-p)
           (nelisp-ec-buffer-p buffer))
      (nelisp-ec-with-current-buffer buffer
        (nelisp-ec-buffer-string))
    (with-current-buffer buffer
      (buffer-string))))

(defun emacs-special-buffers--trim-message-log ()
  "Trim `messages-buffer-name' according to `message-log-max'."
  (when (natnump message-log-max)
    (let ((buffer (emacs-special-buffers--buffer-for-log messages-buffer-name))
          (limit message-log-max))
      (if (and (fboundp 'nelisp-ec-buffer-p) (nelisp-ec-buffer-p buffer))
          (let* ((text (emacs-special-buffers--buffer-string buffer))
                 (trimmed (emacs-special-buffers--last-n-lines text limit)))
            (unless (equal text trimmed)
              (emacs-special-buffers--replace-buffer-text buffer trimmed)))
        ;; Delete the prefix in place, preserving markers in the retained
        ;; lines and avoiding a copy of the log on each message.
        (with-current-buffer buffer
          (save-restriction
            (widen)
            (when (> (buffer-size) limit)
              (save-excursion
                (goto-char (point-max))
                (unless (= limit 0)
                  (forward-line (if (bolp) (- limit) (- 1 limit))))
                (when (> (point) (point-min))
                  (let ((inhibit-read-only t)
                        (inhibit-modification-hooks t))
                    (delete-region (point-min) (point)))
                  (set-buffer-modified-p nil))))))))))

(defvar emacs-special-buffers-echo-message nil
  "Current interactive echo-area text; nil means the area is clear.")

(defvar emacs-cc-print-1--echo-printed)

(defun emacs-special-buffers--set-echo-message (text)
  "Publish TEXT to known echo-area state holders."
  ;; Any echo change other than printing to t ends GNU's print sequence
  ;; (message_buf_print); the printer sets its own state after calling us.
  (when (boundp 'emacs-cc-print-1--echo-printed)
    (setq emacs-cc-print-1--echo-printed nil))
  (setq emacs-special-buffers-echo-message
        (and text (> (length text) 0) text))
  (when (boundp 'nemacs-next-session-echo-message)
    (setq nemacs-next-session-echo-message (or text ""))))

(defun emacs-special-buffers-switch-to-buffer (name)
  "Switch to special buffer NAME."
  (or (emacs-special-buffers--backend-call :switch name)
      (let ((buf (emacs-special-buffers-ensure-buffer name)))
        (cond
         ((and (fboundp 'nelisp-ec-buffer-p)
               (nelisp-ec-buffer-p buf))
          (when (fboundp 'nelisp-ec-set-buffer)
            (nelisp-ec-set-buffer buf)))
         ((fboundp 'switch-to-buffer)
          (switch-to-buffer buf))
         ((fboundp 'set-buffer)
          (set-buffer buf)))
        buf)))

(defun emacs-special-buffers-message (format-string &rest args)
  "Echo and record formatted message in `messages-buffer-name'.
Nil or empty text clears the echo area and does not log.  In batch mode
both emit a blank stderr line.  `inhibit-message' suppresses display and
stderr output independently of `message-log-max'."
  ;; editfns.c Fmessage: nil or the empty string is not formatted at all.
  (let ((text (and format-string
                   (if (equal format-string "")
                       format-string
                     (apply #'format-message format-string args)))))
    (unless (and (boundp 'inhibit-message) inhibit-message)
      (emacs-special-buffers--set-echo-message (or text "")))
    (when (and text (> (length text) 0) message-log-max)
      (emacs-special-buffers-append-to-buffer
       messages-buffer-name
       (concat text "\n"))
      (emacs-special-buffers--trim-message-log))
    (when (and (emacs-special-buffers--standalone-batch-p)
               (not (and (boundp 'inhibit-message) inhibit-message)))
      (if (fboundp 'nelisp--write-stderr-line)
          (progn
            (when (and (boundp 'emacs-batch-stdio-pending-newline)
                       emacs-batch-stdio-pending-newline)
              (setq emacs-batch-stdio-pending-newline nil)
              (nelisp--write-stderr-line ""))
            (nelisp--write-stderr-line (or text "")))
        (nelisp--write-stdout-bytes (concat "nemacs: " (or text "") "\n"))))
    text))

(defun emacs-special-buffers-display-warning
    (type message &optional level buffer-name)
  "Record warning TYPE and MESSAGE in BUFFER-NAME, defaulting to warnings."
  (ignore level)
  (let ((line (format "Warning [%s]: %s" type message))
        (destination (or buffer-name emacs-special-buffers-warnings-name)))
    (if (and (emacs-special-buffers-special-buffer-p destination)
             ;; With native buffers *Warnings* is an ordinary one, so that
             ;; `get-buffer', `kill-buffer' and the rest take it.
             (not (and (equal destination emacs-special-buffers-warnings-name)
                       (fboundp 'nelisp--native-env)
                       (not (plist-get emacs-special-buffers-backend :append)))))
        (emacs-special-buffers-append-to-buffer destination (concat line "\n"))
      ;; GNU warnings.el creates a normal buffer for an explicit destination,
      ;; such as *Compile-Log*, and disables undo when it creates the buffer.
      (let* ((existing (get-buffer destination))
             (buffer (or existing (get-buffer-create destination))))
        (with-current-buffer buffer
          (unless existing
            (buffer-disable-undo))
          (save-excursion
            (let ((inhibit-read-only t))
              (goto-char (point-max))
              (insert line "\n"))))))
    (emacs-special-buffers-append-to-buffer
     emacs-special-buffers-messages-name
     (concat line "\n"))
    line))

(defun emacs-special-buffers-lwarn (type level message &rest args)
  "Compatibility implementation of `lwarn'."
  (emacs-special-buffers-display-warning
   type (apply #'format message args) level))

(defun emacs-special-buffers-warn (message &rest args)
  "Compatibility implementation of `warn'."
  (apply #'emacs-special-buffers-lwarn 'emacs 'warning message args))

(defun view-echo-area-messages ()
  "Display the persisted echo-area message history."
  (interactive)
  (emacs-special-buffers-switch-to-buffer
   emacs-special-buffers-messages-name))

(defun scratch-buffer ()
  "Switch to `*scratch*', creating it if needed."
  (interactive)
  (emacs-special-buffers-switch-to-buffer
   emacs-special-buffers-scratch-name))

(defun messages-buffer ()
  "Switch to `*Messages*', creating it if needed."
  (interactive)
  (emacs-special-buffers-switch-to-buffer messages-buffer-name))

(defun warnings-buffer ()
  "Switch to `*Warnings*', creating it if needed."
  (interactive)
  (emacs-special-buffers-switch-to-buffer
   emacs-special-buffers-warnings-name))

(defun get-scratch-buffer-create ()
  "Return the `*scratch*` buffer, creating it if needed."
  (or (get-buffer "*scratch*")
      (let ((scratch (get-buffer-create "*scratch*")))
        (with-current-buffer scratch
          (when initial-scratch-message
            (insert (substitute-command-keys initial-scratch-message))
            (set-buffer-modified-p nil))
          (funcall initial-major-mode)
          (when (eq initial-major-mode 'lisp-interaction-mode)
            (setq-local trusted-content :all)))
        scratch)))

(defun emacs-special-buffers--standalone-p ()
  "Return non-nil when running under the standalone NeLisp reader."
  (or (fboundp 'nl-write-file)
      (not (boundp 'emacs-version))))

(defun emacs-special-buffers--standalone-batch-p ()
  "Return non-nil when standalone batch messages should use stdio."
  (and (boundp 'noninteractive)
       noninteractive
       (emacs-special-buffers--standalone-p)
       (fboundp 'nelisp--write-stdout-bytes)))

;; `warn', `lwarn' and `display-warning' are GNU's: autoloaded from
;; warnings.el, which prints to stderr in batch and fills *Warnings*.
(when (emacs-special-buffers--standalone-p)
  (dolist (function '(display-warning lwarn warn))
    (fmakunbound function)
    (autoload function "warnings")))

(provide 'emacs-special-buffers)

;;; emacs-special-buffers.el ends here
(when (and (get-buffer "*scratch*") (boundp 'initial-major-mode) (fboundp initial-major-mode))
  (with-current-buffer "*scratch*"
    (when (and (boundp 'initial-scratch-message) initial-scratch-message
               (= (buffer-size) 0))
      (insert (substitute-command-keys initial-scratch-message))
      (set-buffer-modified-p nil))
    (when (and (eq major-mode 'fundamental-mode)
               (not (eq initial-major-mode 'fundamental-mode)))
      (funcall initial-major-mode))
    (when (eq major-mode 'lisp-interaction-mode)
      (setq-local trusted-content :all))))