;;; emacs-command-loop.el --- Command-loop substrate (Phase B.1)  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Doc 51 Track B (2026-05-03) — Layer 2.
;;
;; Phase B.1 = the foundation half of the command loop: the unread
;; event queue, the command-bookkeeping state vars (`this-command' /
;; `last-command' / `last-{input,command}-event' / `quit-flag' /
;; `inhibit-quit' / `real-this-command'), and the basic readers
;; (`read-event' / `read-char') that drain the queue.
;;
;; Higher-level pieces — `read-key-sequence' (B.2),
;; `call-interactively' (B.3), `command-loop-1' (B.4),
;; `execute-extended-command' (B.5), keyboard-quit / `recursive-edit'
;; (B.6) — build on this substrate.
;;
;; Test injection: callers (= ERTs and the future
;; `command-loop-1' driver) push events with
;; `emacs-command-loop-feed-events'.  Under standalone NeLisp the
;; bridge `emacs-command-loop-builtins' also exposes the
;; conventional `unread-command-events' defvar, and
;; `emacs-command-loop-read-event' will drain that as a fallback so
;; the standard `(setq unread-command-events ...)' idiom keeps
;; working without going through the prefixed feed.

;;; Code:

(require 'cl-lib)

;;;; --- error symbols --------------------------------------------------

(define-error 'emacs-command-loop-error "Command-loop error")
(define-error 'emacs-command-loop-no-input
  "No input event available" 'emacs-command-loop-error)
(define-error 'emacs-command-loop-quit
  "Quit during command loop" 'emacs-command-loop-error)

;;;; --- state ----------------------------------------------------------

(defvar emacs-command-loop--unread-events nil
  "Substrate-internal pending event queue, head consumed first.")

(defvar emacs-command-loop--this-command nil
  "Command currently being executed.  Mirrors `this-command'.")

(defvar emacs-command-loop--last-command nil
  "Command executed by the most recent complete command-loop iteration.")

(defvar emacs-command-loop--last-error nil
  "Original most recent recovered condition, for internal diagnostics.
Retained until explicit loop reset; echo text alone loses the condition type.")

(defvar emacs-command-loop--real-this-command nil
  "Command actually dispatched, even if `this-command' was overwritten
mid-execution by a remap.")

(defvar emacs-command-loop--this-command-key-events []
  "Canonical events that invoked the current command, including modifiers.")

(defvar emacs-command-loop--this-command-keys ""
  "String of raw key events that triggered the current command.
Cleared on every fresh read-key-sequence iteration.")

(defvar emacs-command-loop--last-command-event nil
  "Last event in the key sequence that triggered the current command.")

(defvar emacs-command-loop--last-input-event nil
  "Most recent event read by `emacs-command-loop-read-event'.")

(defvar emacs-command-loop--in-menu-sequence nil
  "Non-nil while reading the item symbols of a menu-bar/tool-bar event.")
(defvar emacs-command-loop--last-nonmenu-event nil
  "Most recent input event that did not come from a menu bar.")

(defvar emacs-command-loop--quit-flag nil
  "Non-nil = quit was requested; checked at safe points by the loop.")

(defvar emacs-command-loop--inhibit-quit nil
  "Non-nil = `quit-flag' is not honoured (= protects critical sections).")

(defvar emacs-command-loop--throw-on-input nil
  "Tag to `throw' to when the next event is read; used for nested loops.")

(defvar emacs-command-loop--called-interactively nil
  "Non-nil within the dynamic extent of an interactive call (Doc 06 A5).
Read by `called-interactively-p'.  This approximates the host's call-stack
inspection: nested *programmatic* calls inside an interactive command are not
distinguished without frame-level introspection.")

(when (fboundp 'nl-ffi-call)
  (defvar noninteractive))

(defvar emacs-command-loop--dispatching-p nil
  "Non-nil while step owns hook ordering and command completion.")

(defvar emacs-edit--pure-buffer-context nil)

;;;; --- GUI bridge command context ------------------------------------

(defvar emacs-command-loop-gui-backend nil
  "PLIST of GUI bridge command-loop backend callbacks.
The core command loop owns command/key dispatch sequencing; the backend
owns transport-specific state changes.")

(defvar emacs-command-loop-gui-command nil
  "Command symbol currently selected by the GUI bridge.")

(defvar emacs-command-loop-gui-effective-command ""
  "User-visible command string currently selected by the GUI bridge.")

(defvar emacs-command-loop-gui-keys ""
  "Raw key sequence string currently selected by the GUI bridge.")

(defvar emacs-command-loop-gui-arg ""
  "Command argument string currently selected by the GUI bridge.")

(defvar emacs-command-loop-gui-status "ok"
  "Status string returned to the GUI bridge.")

(defvar emacs-command-loop-gui-prefix-arg ""
  "Bridge textual prefix arg pending for the next GUI command.")

;;;; --- reset / lifecycle ---------------------------------------------

(defun emacs-command-loop-reset ()
  "Reset all substrate state.  Tests call this in `unwind-protect' tails."
  (setq emacs-command-loop--unread-events       nil
        emacs-command-loop--this-command        nil
        emacs-command-loop--last-command        nil
        emacs-command-loop--last-error          nil
        emacs-command-loop--real-this-command   nil
        emacs-command-loop--this-command-key-events []
        emacs-command-loop--this-command-keys   ""
        emacs-command-loop--last-command-event  nil
        emacs-command-loop--last-input-event    nil
        emacs-command-loop--last-nonmenu-event  nil
        emacs-command-loop--quit-flag           nil
        emacs-command-loop--inhibit-quit        nil
        emacs-command-loop--throw-on-input      nil
        emacs-command-loop-gui-backend          nil
        emacs-command-loop-gui-command          nil
        emacs-command-loop-gui-effective-command ""
        emacs-command-loop-gui-keys             ""
        emacs-command-loop-gui-arg              ""
        emacs-command-loop-gui-status           "ok"
        emacs-command-loop-gui-prefix-arg       "")
  ;; Phase B.5 additions — declared below this defun, so guarded
  ;; (= avoids a forward-reference void-variable).
  (when (boundp 'emacs-command-loop--prefix-arg)
    (setq emacs-command-loop--prefix-arg nil))
  (when (boundp 'emacs-command-loop--current-prefix-arg)
    (setq emacs-command-loop--current-prefix-arg nil))
  (when (boundp 'prefix-arg) (set 'prefix-arg nil))
  (when (boundp 'current-prefix-arg) (set 'current-prefix-arg nil))
  (when (boundp 'last-prefix-arg) (set 'last-prefix-arg nil))
  (when (boundp 'real-last-command) (set 'real-last-command nil)))

;;;; --- GUI bridge helpers --------------------------------------------

;;;###autoload
(defun emacs-command-loop-gui-register-backend (&rest backend)
  "Register BACKEND as the GUI bridge command-loop adapter.
BACKEND is a plist.  Passing nil clears the adapter."
  (setq emacs-command-loop-gui-backend backend))

(defun emacs-command-loop-gui--backend-call (key &rest args)
  "Call GUI backend function KEY with ARGS, if it is registered."
  (let ((fn (and emacs-command-loop-gui-backend
                 (plist-get emacs-command-loop-gui-backend key))))
    (when fn
      (apply fn args))))

(defun emacs-command-loop-gui--backend-function (key)
  "Return GUI backend function KEY, or nil."
  (and emacs-command-loop-gui-backend
       (plist-get emacs-command-loop-gui-backend key)))

;;;###autoload
(defun emacs-command-loop-gui-refresh-context-from-backend ()
  "Refresh GUI command context from backend current-value callbacks.
This lets the command-loop runtime own context ingestion while the GUI
bridge remains a transport adapter.  Missing callbacks leave the
existing in-memory context unchanged."
  (when (emacs-command-loop-gui--backend-function :current-command)
    (emacs-command-loop-gui--set-command
     (emacs-command-loop-gui--backend-call :current-command)))
  (when (emacs-command-loop-gui--backend-function :current-effective-command)
    (emacs-command-loop-gui--set-effective-command
     (emacs-command-loop-gui--backend-call :current-effective-command)))
  (when (emacs-command-loop-gui--backend-function :current-keys)
    (setq emacs-command-loop-gui-keys
          (emacs-command-loop-gui--backend-call :current-keys)))
  (when (emacs-command-loop-gui--backend-function :current-arg)
    (emacs-command-loop-gui--set-arg
     (emacs-command-loop-gui--backend-call :current-arg)))
  (when (emacs-command-loop-gui--backend-function :current-status)
    (emacs-command-loop-gui--set-status
     (emacs-command-loop-gui--backend-call :current-status)))
  (when (emacs-command-loop-gui--backend-function :current-prefix-arg)
    (emacs-command-loop-gui--set-prefix-arg
     (emacs-command-loop-gui--backend-call :current-prefix-arg)))
  (list :command emacs-command-loop-gui-command
        :effective-command emacs-command-loop-gui-effective-command
        :keys emacs-command-loop-gui-keys
        :arg emacs-command-loop-gui-arg
        :status emacs-command-loop-gui-status
        :prefix-arg emacs-command-loop-gui-prefix-arg))

;;;###autoload
(defun emacs-command-loop-gui-keymap-command (source key)
  "Return the command name for KEY in GUI keymap SOURCE.
SOURCE is a newline-separated KEY<TAB>COMMAND table.  Return the empty
string when KEY is not present."
  (let ((source (or source ""))
        (key (or key ""))
        (found ""))
    (if (fboundp 'str-kv-line)
        (str-kv-line source key)
      (let ((index 0)
            (start 0))
        (while (and (<= index (length source)) (equal found ""))
          (if (or (= index (length source))
                  (= (aref source index) 10))
              (let ((line (substring source start index))
                    (tab 0))
                (while (and (< tab (length line))
                            (not (= (aref line tab) 9)))
                  (setq tab (+ tab 1)))
                (when (and (< tab (length line))
                           (equal key (substring line 0 tab)))
                  (setq found (substring line (+ tab 1))))
                (setq start (+ index 1)))
            nil)
          (setq index (+ index 1)))
        found))))

;;;###autoload
(defun emacs-command-loop-gui-lookup-key-sequence-from-sources (key &rest sources)
  "Return the first command name bound to KEY in SOURCES.
Each source is a newline-separated KEY<TAB>COMMAND table.  Sources are
checked in order, so callers can preserve user, mode-local, then global
precedence without concatenating transport data in the bridge adapter."
  (let ((found ""))
    (while (and sources (equal found ""))
      (setq found
            (emacs-command-loop-gui-keymap-command
             (or (car sources) "")
             (or key "")))
      (setq sources (cdr sources)))
    found))

(defun emacs-command-loop-gui--set-command (command)
  "Set the active GUI bridge COMMAND."
  (setq emacs-command-loop-gui-command command)
  (emacs-command-loop-gui--backend-call :set-command command)
  command)

(defun emacs-command-loop-gui--set-effective-command (name)
  "Set the active GUI bridge effective command NAME."
  (setq emacs-command-loop-gui-effective-command name)
  (emacs-command-loop-gui--backend-call :set-effective-command name)
  name)

(defun emacs-command-loop-gui--set-status (status)
  "Set the active GUI bridge STATUS."
  (setq emacs-command-loop-gui-status status)
  (emacs-command-loop-gui--backend-call :set-status status)
  status)

(defun emacs-command-loop-gui--set-arg (arg)
  "Set the active GUI bridge argument ARG."
  (setq emacs-command-loop-gui-arg arg)
  (emacs-command-loop-gui--backend-call :set-arg arg)
  arg)

(defun emacs-command-loop-gui--set-keys (keys)
  "Set the active GUI bridge key sequence KEYS."
  (setq emacs-command-loop-gui-keys keys)
  (emacs-command-loop-gui--backend-call :set-keys keys)
  keys)

(defun emacs-command-loop-gui--set-prefix-arg (arg)
  "Set the active GUI bridge textual prefix ARG."
  (setq emacs-command-loop-gui-prefix-arg arg)
  (emacs-command-loop-gui--backend-call :set-prefix-arg arg)
  arg)

;;;###autoload
(defun emacs-command-loop-gui-set-context (&rest plist)
  "Update the GUI bridge command context from PLIST.
Recognized keys are `:command', `:effective-command', `:keys', `:arg',
`:status', and `:prefix-arg'."
  (when (plist-member plist :command)
    (emacs-command-loop-gui--set-command (plist-get plist :command)))
  (when (plist-member plist :effective-command)
    (emacs-command-loop-gui--set-effective-command
     (plist-get plist :effective-command)))
  (when (plist-member plist :keys)
    (emacs-command-loop-gui--set-keys (plist-get plist :keys)))
  (when (plist-member plist :arg)
    (emacs-command-loop-gui--set-arg (plist-get plist :arg)))
  (when (plist-member plist :status)
    (emacs-command-loop-gui--set-status (plist-get plist :status)))
  (when (plist-member plist :prefix-arg)
    (emacs-command-loop-gui--set-prefix-arg (plist-get plist :prefix-arg)))
  plist)

;;;###autoload
(defun emacs-command-loop-gui-command-execution-state
    (command effective arg &optional status)
  "Return frontend-neutral GUI command execution state.
COMMAND may be a symbol or command-name string.  EFFECTIVE is the command
name exposed to bridge transports, ARG is the textual command argument, and
STATUS defaults to \"ok\"."
  (let* ((command-symbol
          (cond
           ((symbolp command) command)
           ((and (stringp command) (not (equal command "")))
            (intern command))
           (t nil)))
         (effective-name
          (or effective
              (cond
               ((symbolp command) (symbol-name command))
               ((stringp command) command)
               (t "")))))
    (list :command command-symbol
          :effective-command effective-name
          :arg (or arg "")
          :status (or status "ok"))))

;;;###autoload
(defun emacs-command-loop-gui-replace-execution-state (command from to)
  "Return GUI command execution state for a two-argument replace command.
FROM becomes the primary bridge argument and TO is returned as
`:minibuffer-arg' for bridge transports that keep the replacement text in a
separate minibuffer lane."
  (let ((state (emacs-command-loop-gui-command-execution-state
                command command from "ok")))
    (append state
            (list :minibuffer-arg (or to "")
                  :save-undo t))))

;;;###autoload
(defun emacs-command-loop-gui-ingest-request-context (&rest plist)
  "Normalize one GUI bridge request into command-loop context.
The bridge adapter owns transport reads.  This helper owns command-loop
request semantics: command-name interning, raw-key requests clearing the
direct command lane, minibuffer text promotion, prefix arg import, and
initial status.  Recognized keys are `:command-name', `:keys', `:arg',
`:minibuffer-text', `:prefix-arg', and `:status'."
  (let* ((command-name (or (plist-get plist :command-name) ""))
         (keys (or (plist-get plist :keys) ""))
         (arg (or (plist-get plist :arg) ""))
         (minibuffer-text (or (plist-get plist :minibuffer-text) ""))
         (prefix-arg (or (plist-get plist :prefix-arg) ""))
         (status (or (plist-get plist :status) "ok"))
         (raw-key-request-p (not (equal keys "")))
         (command (cond
                   (raw-key-request-p nil)
                   ((symbolp command-name) command-name)
                   ((and (stringp command-name)
                         (not (equal command-name "")))
                    (intern command-name))
                   (t nil)))
         (effective-command (cond
                             (raw-key-request-p "")
                             ((symbolp command-name)
                              (symbol-name command-name))
                             ((stringp command-name) command-name)
                             (t ""))))
    (emacs-command-loop-gui--set-command command)
    (emacs-command-loop-gui--set-effective-command effective-command)
    (emacs-command-loop-gui--set-keys keys)
    (emacs-command-loop-gui--set-arg arg)
    (emacs-command-loop-gui--set-prefix-arg prefix-arg)
    (emacs-command-loop-gui--set-status status)
    (if (not raw-key-request-p)
        nil
      (progn
        (emacs-command-loop-gui--backend-call :clear-command-request)
        (emacs-command-loop-gui--set-command nil)
        (emacs-command-loop-gui--set-effective-command "")))
    (if (if (not raw-key-request-p)
            nil
          (not (equal minibuffer-text "")))
        (emacs-command-loop-gui--set-arg minibuffer-text)
      nil)
    (list :command emacs-command-loop-gui-command
          :effective-command emacs-command-loop-gui-effective-command
          :keys emacs-command-loop-gui-keys
          :arg emacs-command-loop-gui-arg
          :status emacs-command-loop-gui-status
          :prefix-arg emacs-command-loop-gui-prefix-arg)))

(defconst emacs-command-loop-gui-benign-status-command-names
  '("org-metaright" "org-metaleft" "ignore")
  "GUI bridge command names whose writeback status should remain ok.")

;;;###autoload
(defun emacs-command-loop-gui-finalize-status (&rest plist)
  "Return the writeback lane for the current GUI bridge status.
The command-loop runtime owns status classification.  The bridge backend
owns transport writes for each lane.  Recognized PLIST keys are
`:command', `:effective-command', and `:status'.  Return one of
`read-only', `unsupported', `error', `minibuffer', `prefix-arg', or
`normal'."
  (let* ((command (if (plist-member plist :command)
                      (plist-get plist :command)
                    emacs-command-loop-gui-command))
         (effective-command
          (if (plist-member plist :effective-command)
              (plist-get plist :effective-command)
            emacs-command-loop-gui-effective-command))
         (status (if (plist-member plist :status)
                     (plist-get plist :status)
                   emacs-command-loop-gui-status))
         (command-name (cond
                        ((symbolp command) (symbol-name command))
                        ((stringp command) command)
                        (t "")))
         (effective-name (if (stringp effective-command)
                             effective-command
                           "")))
    (when (or (member command-name
                      emacs-command-loop-gui-benign-status-command-names)
              (member effective-name
                      emacs-command-loop-gui-benign-status-command-names))
      (setq status "ok")
      (emacs-command-loop-gui--set-status status))
    (cond
     ((equal status "read-only") 'read-only)
     ((equal status "unsupported") 'unsupported)
     ((or (equal status "file-not-found")
          (equal status "permission-denied")
          (equal status "error")
          (emacs-command-loop-gui--backend-call :error-status-p status))
      'error)
     ((equal status "minibuffer") 'minibuffer)
     ((equal status "prefix-arg") 'prefix-arg)
     (t 'normal))))

;;;###autoload
(defun emacs-command-loop-gui-finalize-status-current-context ()
  "Refresh GUI context and return the current writeback lane."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-finalize-status))

;;;###autoload
(defun emacs-command-loop-gui-writeback-command-name
    (&optional command effective-command)
  "Return the GUI bridge command name used for post-command writeback.
COMMAND is the requested command symbol.  EFFECTIVE-COMMAND is the
string command name after key/minibuffer dispatch.  Most requests use
EFFECTIVE-COMMAND directly, but command-loop owns the minibuffer followup
normalization for commands whose writeback must be attributed to the
original command."
  (cond
   ((and (equal effective-command "minibuffer")
         (eq command 'project-query-replace-regexp))
    "project-query-replace-regexp")
   ((stringp effective-command)
    effective-command)
   ((and effective-command (symbolp effective-command))
    (symbol-name effective-command))
   ((and command (symbolp command))
    (symbol-name command))
   ((stringp command)
    command)
   (t "")))

;;;###autoload
(defun emacs-command-loop-gui-writeback-command-name-current-context ()
  "Refresh GUI context and return its post-command writeback command name."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-writeback-command-name
   emacs-command-loop-gui-command
   emacs-command-loop-gui-effective-command))

;;;###autoload
(defun emacs-command-loop-gui-write-post-command-state
    (&optional command effective-command status)
  "Flush GUI bridge post-command state through backend callbacks.
The command-loop runtime owns the ordering and status lane decision.
The GUI bridge backend owns the transport writes behind each callback.
Return a plist with `:command-name' and `:lane'."
  (let* ((command (or command emacs-command-loop-gui-command))
         (effective-command
          (or effective-command emacs-command-loop-gui-effective-command))
         (status (or status emacs-command-loop-gui-status))
         (command-name
          (emacs-command-loop-gui-writeback-command-name
           command effective-command)))
    (dolist (callback '(:clear-display-prefix-after-command
                        :write-minibuffer-state
                        :write-redisplay-state
                        :write-prefix-arg-state
                        :write-kmacro-state
                        :write-last-command-state
                        :write-kill-ring-state
                        :write-window-split-delta
                        :write-window-dedicated-state
                        :write-side-windows-state
                        :write-frame-state))
      (emacs-command-loop-gui--backend-call callback))
    (list :command-name command-name
          :lane (emacs-command-loop-gui-finalize-status
                 :command command
                 :effective-command effective-command
                 :status status))))

;;;###autoload
(defun emacs-command-loop-gui-write-post-command-state-current-context ()
  "Refresh GUI context and flush post-command state through the backend."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-write-post-command-state
   emacs-command-loop-gui-command
   emacs-command-loop-gui-effective-command
   emacs-command-loop-gui-status))

;;;###autoload
(defun emacs-command-loop-gui-lane-writeback-spec (&optional lane)
  "Return GUI transport writeback spec for post-command LANE.
The command loop owns which pieces of state a status lane exposes; the
GUI bridge backend owns the concrete transport writes."
  (let ((lane (cond
               ((symbolp lane) lane)
               ((stringp lane) (intern lane))
               (t 'normal))))
    (cond
     ((eq lane 'read-only)
      '(:status t :buffer t :read-only-one t
        :point t :mark t :window-start t :written t))
     ((eq lane 'unsupported)
      '(:status t))
     ((eq lane 'error)
      '(:status t :buffer t :file t :read-only t
        :point t :mark t :window-start t :written t))
     ((eq lane 'minibuffer)
      '(:status t :minibuffer t :buffer t
        :point t :mark t :window-start t :written t))
     ((eq lane 'prefix-arg)
      '(:status t :point t :mark t :window-start t
        :prefix-arg t :written t))
     (t nil))))

;;;###autoload
(defun emacs-command-loop-gui-writeback-spec-flag (spec key)
  "Return non-nil when GUI writeback SPEC enables KEY.
SPEC is a plist returned by `emacs-command-loop-gui-lane-writeback-spec'."
  (and spec (plist-get spec key)))

;;;###autoload
(defun emacs-command-loop-gui-write-lane-state (&optional lane)
  "Write GUI bridge transport state for post-command LANE.
The command-loop runtime owns the lane spec and callback ordering.  The
registered GUI backend owns concrete transport writes.  Return non-nil
when LANE has a writeback spec."
  (let ((spec (emacs-command-loop-gui-lane-writeback-spec lane)))
    (when spec
      (when (emacs-command-loop-gui-writeback-spec-flag spec :status)
        (emacs-command-loop-gui--backend-call :write-status-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :minibuffer)
        (emacs-command-loop-gui--backend-call :write-minibuffer-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :buffer)
        (emacs-command-loop-gui--backend-call :write-buffer-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :file)
        (emacs-command-loop-gui--backend-call :write-file-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :read-only-one)
        (emacs-command-loop-gui--backend-call :write-read-only-one-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :read-only)
        (emacs-command-loop-gui--backend-call :write-read-only-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :point)
        (emacs-command-loop-gui--backend-call :write-point-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :mark)
        (emacs-command-loop-gui--backend-call :write-mark-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :window-start)
        (emacs-command-loop-gui--backend-call :write-window-start-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :prefix-arg)
        (emacs-command-loop-gui--backend-call :write-prefix-arg-state))
      (when (emacs-command-loop-gui-writeback-spec-flag spec :written)
        (emacs-command-loop-gui--backend-call :mark-written-state))
      t)))

;;;###autoload
(defun emacs-command-loop-gui-apply-post-command-writeback
    (&optional command effective-command status)
  "Apply GUI bridge post-command writeback policy through backend callbacks.
Return a plist with `:command-name', `:lane', `:lane-name', and
`:lane-written-p'.  When the status lane is handled through shared lane
writeback callbacks, `:command-name' is the empty string and `:lane-name'
is \"normal\" so bridge adapters do not repeat the same lane writes."
  (let* ((post-command-state
          (emacs-command-loop-gui-write-post-command-state
           command effective-command status))
         (command-name (or (plist-get post-command-state :command-name)
                           ""))
         (lane (or (plist-get post-command-state :lane) 'normal))
         (lane-written-p (emacs-command-loop-gui-write-lane-state lane)))
    (if lane-written-p
        (list :command-name ""
              :lane 'normal
              :lane-name "normal"
              :lane-written-p t)
      (list :command-name command-name
            :lane lane
            :lane-name (cond
                        ((symbolp lane) (symbol-name lane))
                        ((stringp lane) lane)
                        (t "normal"))
            :lane-written-p nil))))

(defun emacs-command-loop-gui--commandp (command)
  "Return non-nil when COMMAND is executable in the GUI bridge context."
  (or (emacs-command-loop-gui--backend-call :commandp command)
      (emacs-command-loop-gui-command-accepted-p command)))

(defun emacs-command-loop-gui--call-command (command)
  "Call COMMAND through the backend or by direct `funcall'."
  (let ((adapter-kind (emacs-command-loop-gui-command-adapter-kind command)))
    (if adapter-kind
        (emacs-command-loop-gui--backend-call :call-adapted-command
                                              command adapter-kind)
      (if (emacs-command-loop-gui--backend-function :call-command)
          (emacs-command-loop-gui--backend-call :call-command command)
        (if (and (symbolp command) (fboundp command))
            (funcall command)
          (if (functionp command)
              (funcall command)
            nil))))))

;;;###autoload
(defun emacs-command-loop-gui-before-command (&optional command)
  "Run GUI bridge pre-command policy for COMMAND.
The command loop owns the policy: `cycle-spacing' preserves its own
cycle state, while other commands clear it through the transport backend."
  (let ((command (or command emacs-command-loop-gui-command)))
    (if (equal (cond
                ((symbolp command) (symbol-name command))
                ((stringp command) command)
                (t ""))
               "cycle-spacing")
        nil
      (or (emacs-command-loop-gui--backend-call
           :clear-cycle-spacing-state)
          (emacs-command-loop-gui--backend-call
           :before-command command)))))

;;;###autoload
(defun emacs-command-loop-gui-self-insert-key-text (&optional keys)
  "Return text inserted by an unbound GUI bridge KEYS sequence, or nil.
Single-character keys insert themselves.  The bridge spelling `SPC'
inserts a literal space."
  (let ((keys (or keys emacs-command-loop-gui-keys "")))
    (cond
     ((equal keys "SPC") " ")
     ((= (length keys) 1) keys)
     (t nil))))

;;;###autoload
(defun emacs-command-loop-gui-minibuffer-active-p ()
  "Return non-nil when the GUI bridge minibuffer is active."
  (emacs-command-loop-gui--backend-call :minibuffer-active-p))

;;;###autoload
(defun emacs-command-loop-gui-minibuffer-key ()
  "Return the current GUI bridge minibuffer key sequence."
  (or (emacs-command-loop-gui--backend-call :minibuffer-key)
      emacs-command-loop-gui-keys
      ""))

;;;###autoload
(defun emacs-command-loop-gui-minibuffer-initial-input ()
  "Return initial input used when a GUI key starts the minibuffer."
  (or (emacs-command-loop-gui--backend-call :minibuffer-initial-input)
      emacs-command-loop-gui-arg
      ""))

;;;###autoload
(defun emacs-command-loop-gui-finish-command ()
  "Finish GUI bridge command bookkeeping.
This promotes `this-command' to `last-command' without clearing the GUI
bridge key/status transport.  The regular command-loop finisher also
clears `this-command-keys', which is not always appropriate for the
source-v1 bridge image."
  (setq emacs-command-loop--last-command emacs-command-loop--this-command
        emacs-command-loop--this-command nil
        emacs-command-loop--real-this-command nil)
  emacs-command-loop--last-command)

;;;###autoload
(defun emacs-command-loop-gui-minibuffer-handle-key ()
  "Handle the current GUI key when the minibuffer is already active.
The command-loop owns the dispatch branch.  `emacs-minibuffer' owns
minibuffer key semantics; the backend remains a transport adapter."
  (let ((explicit-context
         (or (emacs-command-loop-gui--backend-function :minibuffer-key)
             (emacs-command-loop-gui--backend-function :minibuffer-purpose))))
    (cond
     ((and explicit-context
           (fboundp 'emacs-minibuffer-gui-handle-key))
      (emacs-minibuffer-gui-handle-key
       (emacs-command-loop-gui-minibuffer-key)
       (or (emacs-command-loop-gui--backend-call :minibuffer-purpose)
           nil)))
     ((fboundp 'emacs-minibuffer-gui-handle-key-current-context)
      (emacs-minibuffer-gui-handle-key-current-context))
     ((fboundp 'emacs-minibuffer-gui-handle-key)
      (emacs-minibuffer-gui-handle-key
       (emacs-command-loop-gui-minibuffer-key)
       (or (emacs-command-loop-gui--backend-call :minibuffer-purpose)
           nil)))
     (t
      (emacs-command-loop-gui--backend-call :minibuffer-handle-key)))))

;;;###autoload
(defun emacs-command-loop-gui-maybe-start-minibuffer ()
  "Start a GUI minibuffer for the current key sequence when appropriate.
Mode-local minibuffer keymap entries are checked before the global GUI
minibuffer keymap when `emacs-minibuffer' provides the runtime helper."
  (let ((explicit-context
         (or (emacs-command-loop-gui--backend-function
              :minibuffer-mode-keymap-source)
             (emacs-command-loop-gui--backend-function
              :minibuffer-keymap-source)
             (emacs-command-loop-gui--backend-function :minibuffer-key)
             (emacs-command-loop-gui--backend-function
              :minibuffer-initial-input))))
    (cond
     ((and explicit-context
           (fboundp 'emacs-minibuffer-gui-maybe-start-from-keymaps))
      (emacs-minibuffer-gui-maybe-start-from-keymaps
       (or (emacs-command-loop-gui--backend-call
            :minibuffer-mode-keymap-source)
           "")
       (or (emacs-command-loop-gui--backend-call
            :minibuffer-keymap-source)
           "")
       (emacs-command-loop-gui-minibuffer-key)
       (emacs-command-loop-gui-minibuffer-initial-input)))
     ((fboundp 'emacs-minibuffer-gui-maybe-start-current-context)
      (emacs-minibuffer-gui-maybe-start-current-context))
     ((fboundp 'emacs-minibuffer-gui-maybe-start-from-keymaps)
      (emacs-minibuffer-gui-maybe-start-from-keymaps
       (or (emacs-command-loop-gui--backend-call
            :minibuffer-mode-keymap-source)
           "")
       (or (emacs-command-loop-gui--backend-call
            :minibuffer-keymap-source)
           "")
       (emacs-command-loop-gui-minibuffer-key)
       (emacs-command-loop-gui-minibuffer-initial-input)))
     (t
      (emacs-command-loop-gui--backend-call :maybe-start-minibuffer)))))

;;;###autoload
(defvar emacs-command-loop-command-serial)

(defun emacs-command-loop-gui-call-interactively (&optional command)
  "Call COMMAND in the GUI bridge context.
When COMMAND is nil, use `emacs-command-loop-gui-command'."
  (let ((resolved-command (or command emacs-command-loop-gui-command)))
    (when resolved-command
      (emacs-command-loop-gui--set-command resolved-command)
      (emacs-command-loop-set-this-command resolved-command)
      (setq emacs-command-loop-command-serial
            (1+ emacs-command-loop-command-serial))
      (let ((result (emacs-command-loop-gui--call-command resolved-command)))
        ;; Source-v1 bridge images currently route
        ;; `emacs-command-loop-clear-this-command-keys' through transport
        ;; status state.  Preserve command bookkeeping here without letting
        ;; a failed bridge command be reset to "ok".
        (emacs-command-loop-gui-finish-command)
        result))))

;;;###autoload
(defun emacs-command-loop-gui-call-interactively-context (&rest plist)
  "Set GUI bridge command context from PLIST and call it interactively."
  (apply #'emacs-command-loop-gui-set-context plist)
  (emacs-command-loop-gui-call-interactively
   emacs-command-loop-gui-command))

;;;###autoload
(defun emacs-command-loop-gui-call-interactively-current-context ()
  "Refresh GUI context from the backend and call its current command."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-call-interactively
   emacs-command-loop-gui-command))

;;;###autoload
(defun emacs-command-loop-gui-command-execute-call (&optional command)
  "Run COMMAND after command-execute admission checks.
This helper owns the final GUI command execution choice: run normal
commands through `emacs-command-loop-gui-call-interactively', or use
prefix-arg execution when a textual GUI prefix arg is pending.  COMMAND
defaults to `emacs-command-loop-gui-command'."
  (let ((command (or command emacs-command-loop-gui-command)))
    (when command
      (emacs-command-loop-gui--set-command command))
    (when (emacs-command-loop-gui--backend-function :current-prefix-arg)
      (emacs-command-loop-gui--set-prefix-arg
       (emacs-command-loop-gui--backend-call :current-prefix-arg)))
    (emacs-command-loop-gui-before-command command)
    (if (or (not (emacs-command-loop-gui--backend-function
                  :prefix-arg-empty-p))
            (emacs-command-loop-gui--backend-call :prefix-arg-empty-p))
        (emacs-command-loop-gui-call-interactively command)
      (if (emacs-command-loop-gui--backend-function :execute-with-prefix-arg)
          (emacs-command-loop-gui--backend-call :execute-with-prefix-arg)
        (emacs-command-loop-gui-execute-with-prefix-arg)))))

;;;###autoload
(defun emacs-command-loop-gui-command-execute (&optional command)
  "Execute COMMAND using GUI bridge command semantics.
This mirrors the bridge runtime's transport-aware `command-execute':
known commands run through `gui-call-interactively', read-only buffers
can reject mutating commands, prefix-arg commands update prefix state,
and unknown unbound commands become `unsupported'."
  (let ((command (or command emacs-command-loop-gui-command)))
    (emacs-command-loop-gui--set-command command)
    (cond
     ((not (emacs-command-loop-gui--commandp command))
      (emacs-command-loop-gui--set-status "unsupported")
      nil)
     ((and (emacs-command-loop-gui--backend-call :read-only-p)
           (or (emacs-command-loop-gui--backend-call
                :read-only-command-p command)
               (emacs-command-loop-gui-read-only-command-p command)))
      (emacs-command-loop-gui--set-status "read-only")
      nil)
     ((or (emacs-command-loop-gui--backend-call :prefix-command-p command)
          (emacs-command-loop-gui-prefix-command-p command))
      (emacs-command-loop-gui-call-interactively command))
     (t
      (emacs-command-loop-gui-command-execute-call command)))))

;;;###autoload
(defun emacs-command-loop-gui-command-execute-context (&rest plist)
  "Set GUI bridge command context from PLIST and execute its command."
  (apply #'emacs-command-loop-gui-set-context plist)
  (emacs-command-loop-gui-command-execute
   emacs-command-loop-gui-command))

;;;###autoload
(defun emacs-command-loop-gui-command-execute-current-context ()
  "Refresh GUI context from the backend and execute its current command."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-command-execute
   emacs-command-loop-gui-command))

;;;###autoload
(defun emacs-command-loop-gui-execute-extended-command
    (&optional requested minibuffer-arg)
  "Execute REQUESTED as a GUI bridge M-x command.
REQUESTED defaults to `emacs-command-loop-gui-arg'.  MINIBUFFER-ARG
defaults to the backend's `:current-minibuffer-arg' callback.  The
runtime owns M-x command selection and status policy; the bridge backend
owns transport storage and command-specific execution."
  (let ((requested (or requested emacs-command-loop-gui-arg ""))
        (minibuffer-arg
         (or minibuffer-arg
             (emacs-command-loop-gui--backend-call
              :current-minibuffer-arg)
             "")))
    (if (or (equal requested "")
            (equal requested "execute-extended-command"))
        (progn
          (emacs-command-loop-gui--set-status "unsupported")
          nil)
      (emacs-command-loop-gui--set-effective-command requested)
      (emacs-command-loop-gui--set-command (intern requested))
      (when (not (equal minibuffer-arg ""))
        (emacs-command-loop-gui--set-arg minibuffer-arg))
      (let ((result (emacs-command-loop-gui-command-execute)))
        (emacs-command-loop-gui--set-command 'execute-extended-command)
        result))))

;;;###autoload
(defun emacs-command-loop-gui-execute-extended-command-current-context ()
  "Refresh GUI context and execute the current GUI bridge M-x request."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-execute-extended-command))

;;;###autoload
(defun emacs-command-loop-gui-project-command
    (&optional requested command-arg wrapper-command)
  "Execute a GUI project command selected by REQUESTED.
REQUESTED defaults to `emacs-command-loop-gui-arg'.  Empty REQUESTED
defaults to \"project-dired\", matching Emacs project command prompts in
the GUI bridge.  COMMAND-ARG defaults to the backend's
`:current-minibuffer-arg' callback.  WRAPPER-COMMAND is restored as the
current GUI command after the selected command runs."
  (let ((requested (or requested emacs-command-loop-gui-arg ""))
        (command-arg
         (or command-arg
             (emacs-command-loop-gui--backend-call
              :current-minibuffer-arg)
             ""))
        (wrapper-command
         (or wrapper-command emacs-command-loop-gui-command
             'project-any-command)))
    (when (equal requested "")
      (setq requested "project-dired"))
    (emacs-command-loop-gui--set-effective-command requested)
    (emacs-command-loop-gui--set-command (intern requested))
    (emacs-command-loop-gui--set-arg command-arg)
    (let ((result (emacs-command-loop-gui-command-execute)))
      (emacs-command-loop-gui--set-command wrapper-command)
      result)))

;;;###autoload
(defun emacs-command-loop-gui-project-command-current-context
    (&optional wrapper-command)
  "Refresh GUI context and execute a project command request."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-project-command
   nil nil (or wrapper-command emacs-command-loop-gui-command)))

(defconst emacs-command-loop-gui-undo-save-command-names
  '("kill-word"
    "kill-sexp"
    "backward-kill-word"
    "zap-to-char"
    "expand-abbrev"
    "dabbrev-expand"
    "dabbrev-completion"
    "complete-symbol"
    "transpose-words"
    "transpose-sexps"
    "insert-parentheses"
    "move-past-close-and-reindent"
    "fill-paragraph"
    "kill-sentence"
    "backward-kill-sentence"
    "transpose-chars"
    "delete-horizontal-space"
    "cycle-spacing"
    "just-one-space"
    "delete-indentation"
    "comment-line"
    "comment-dwim"
    "upcase-word"
    "downcase-word"
    "capitalize-word"
    "upcase-region"
    "downcase-region"
    "capitalize-region"
    "sort-lines"
    "delete-char"
    "backward-delete-char"
    "delete-backward-char"
    "self-insert-command"
    "insert-char"
    "quoted-insert"
    "indent-for-tab-command"
    "tab-to-tab-stop"
    "indent-region"
    "indent-rigidly"
    "newline"
    "electric-newline-and-maybe-indent"
    "default-indent-new-line"
    "open-line"
    "split-line"
    "delete-blank-lines"
    "kill-line"
    "kill-whole-line"
    "yank"
    "yank-pop"
    "delete-region"
    "kill-region"
    "kill-rectangle"
    "rectangle-number-lines"
    "delete-rectangle"
    "clear-rectangle"
    "open-rectangle"
    "string-rectangle"
    "yank-rectangle"
    "replace-string"
    "replace-regexp"
    "query-replace"
    "query-replace-regexp"
    "project-query-replace-regexp"
    "delete-trailing-whitespace"
    "untabify"
    "insert-file"
    "insert-buffer"
    "insert-register"
    "increment-register")
  "GUI bridge commands that require an undo snapshot before execution.")

;;;###autoload
(defun emacs-command-loop-gui-undo-save-command-p (&optional command)
  "Return non-nil when COMMAND should save GUI undo state before dispatch.
When COMMAND is nil, use `emacs-command-loop-gui-command'."
  (let* ((command (or command emacs-command-loop-gui-command))
         (name (cond
                ((symbolp command) (symbol-name command))
                ((stringp command) command)
                (t nil))))
    (and name
         (member name emacs-command-loop-gui-undo-save-command-names)
         t)))

;;;###autoload
(defun emacs-command-loop-gui-save-undo-if-needed (&optional command)
  "Save GUI undo state for COMMAND when command-loop policy requires it."
  (let ((command (or command emacs-command-loop-gui-command)))
    (cond
     ((emacs-command-loop-gui-undo-save-command-p command)
      (or (emacs-command-loop-gui--backend-call :save-undo-state)
          (emacs-command-loop-gui--backend-call :save-undo-if-needed)))
     (t nil))))

;;;###autoload
(defun emacs-command-loop-gui-key-dispatch-spec
    (&optional resolved keys arg)
  "Return normalized GUI key dispatch data.
RESOLVED is the command name returned by key lookup.  When nil, the GUI
backend's `:lookup-key-sequence' callback is used.  KEYS and ARG default
to the active GUI bridge context.  The returned plist contains
`:command', `:effective-command', `:arg', and `:status'."
  (let* ((resolved (or resolved
                       (emacs-command-loop-gui--backend-call
                        :lookup-key-sequence)
                       ""))
         (keys (or keys emacs-command-loop-gui-keys ""))
         (arg (or arg emacs-command-loop-gui-arg ""))
         (self-insert-text
          (emacs-command-loop-gui-self-insert-key-text keys)))
    (cond
     ((and (equal resolved "") self-insert-text)
      (list :command 'self-insert-command
            :effective-command "self-insert-command"
            :arg (if (equal arg "") self-insert-text arg)
            :status "ok"
            :self-insert-text self-insert-text))
     ((equal resolved "")
      (list :command nil
            :effective-command keys
            :arg arg
            :status "unsupported"))
     (t
      (list :command (intern resolved)
            :effective-command resolved
            :arg arg
            :status "ok")))))

;;;###autoload
(defun emacs-command-loop-gui-dispatch-key-sequence ()
  "Dispatch `emacs-command-loop-gui-keys' in the GUI bridge context.
The backend supplies transport-specific key lookup and minibuffer
operations; this function owns the command selection/status flow."
  (cond
   ((emacs-command-loop-gui--backend-call :quoted-insert-p)
    (emacs-command-loop-gui--backend-call :clear-quoted-insert)
    (let ((arg (or (emacs-command-loop-gui--backend-call
                    :quoted-insert-key-text)
                   "")))
      (emacs-command-loop-gui--set-arg arg)
      (if (equal arg "")
          (progn
            (emacs-command-loop-gui--set-effective-command
             emacs-command-loop-gui-keys)
            (emacs-command-loop-gui--set-status "unsupported")
            nil)
        (emacs-command-loop-gui--set-effective-command "quoted-insert")
        (emacs-command-loop-gui--set-command 'quoted-insert)
        (emacs-command-loop-gui-save-undo-if-needed)
        (emacs-command-loop-gui-command-execute))))
   ((emacs-command-loop-gui-minibuffer-active-p)
    (emacs-command-loop-gui-minibuffer-handle-key))
   ((emacs-command-loop-gui-maybe-start-minibuffer)
    nil)
   (t
    (let* ((spec (emacs-command-loop-gui-key-dispatch-spec))
           (command (plist-get spec :command))
           (effective-command (plist-get spec :effective-command))
           (status (plist-get spec :status))
           (arg (plist-get spec :arg)))
      (when (plist-member spec :self-insert-text)
        (emacs-command-loop-gui--set-arg arg))
      (if (not command)
          (progn
            (emacs-command-loop-gui--set-effective-command effective-command)
            (emacs-command-loop-gui--set-status status)
            nil)
        (emacs-command-loop-gui--set-effective-command effective-command)
        (emacs-command-loop-gui--set-command command)
        (emacs-command-loop-gui-save-undo-if-needed)
        (emacs-command-loop-gui-command-execute))))))

;;;###autoload
(defun emacs-command-loop-gui-dispatch-context (&rest plist)
  "Set GUI bridge command context from PLIST and dispatch the key sequence."
  (apply #'emacs-command-loop-gui-set-context plist)
  (emacs-command-loop-gui-dispatch-key-sequence))

;;;###autoload
(defun emacs-command-loop-gui-dispatch-current-context ()
  "Refresh GUI context from the backend and dispatch its current key sequence."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-dispatch-key-sequence))

;;;###autoload
(defun emacs-command-loop-gui-after-key-dispatch ()
  "Run GUI bridge post-key-dispatch bookkeeping.
This is separated from raw key command selection so bridge adapters can
route every key-dispatch entrypoint through the same command-loop-owned
post-key policy."
  (emacs-command-loop-gui--backend-call :after-key-dispatch))

;;;###autoload
(defun emacs-command-loop-gui-dispatch-key-request ()
  "Dispatch the current GUI key request and run post-key bookkeeping."
  (let ((result (emacs-command-loop-gui-dispatch-key-sequence)))
    (emacs-command-loop-gui-after-key-dispatch)
    result))

;;;###autoload
(defun emacs-command-loop-gui-dispatch-key-request-context (&rest plist)
  "Set GUI bridge command context from PLIST and run a key request."
  (apply #'emacs-command-loop-gui-set-context plist)
  (emacs-command-loop-gui-dispatch-key-request))

;;;###autoload
(defun emacs-command-loop-gui-dispatch-key-request-current-context ()
  "Refresh GUI context from the backend and run a key request."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-dispatch-key-request))

;;;###autoload
(defun emacs-command-loop-gui-run-request ()
  "Run the current GUI bridge request.
Direct command requests execute `emacs-command-loop-gui-command' through
`emacs-command-loop-gui-command-execute'.  Raw key requests dispatch
`emacs-command-loop-gui-keys' through `emacs-command-loop-gui-dispatch-key-sequence'.
The optional backend callback `:after-key-dispatch' is transport-local
bookkeeping such as macro recording."
  (if emacs-command-loop-gui-command
      (progn
        (emacs-command-loop-gui-command-execute)
        'direct)
    (if (equal emacs-command-loop-gui-keys "")
        (progn
          (emacs-command-loop-gui-command-execute)
          'direct)
      (progn
        (emacs-command-loop-gui-dispatch-key-request)
        'key))))

;;;###autoload
(defun emacs-command-loop-gui-run-request-context (&rest plist)
  "Set GUI bridge command context from PLIST and run that request."
  (apply #'emacs-command-loop-gui-set-context plist)
  (emacs-command-loop-gui-run-request))

;;;###autoload
(defun emacs-command-loop-gui-run-request-current-context ()
  "Refresh GUI context from the backend and run the current request."
  (emacs-command-loop-gui-refresh-context-from-backend)
  (emacs-command-loop-gui-run-request))

;;;; --- frontend key dispatch planning --------------------------------

(defun emacs-command-loop-keymap-binding-p (binding)
  "Return non-nil when BINDING is a keymap prefix."
  (or (and (fboundp 'emacs-keymap-keymapp)
           (emacs-keymap-keymapp binding))
      (and (fboundp 'keymapp)
           (keymapp binding))))

(defun emacs-command-loop--control-byte (keysym unicode)
  "Return the control-byte event for KEYSYM/UNICODE, or nil."
  (cond
   ;; Ctrl+Space -> C-@ = 0.
   ((or (= unicode ?\s) (= keysym ?\s)) 0)
   ((and (>= unicode ?a) (<= unicode ?z)) (- unicode (1- ?a)))
   ((and (>= unicode ?A) (<= unicode ?Z)) (- unicode (1- ?A)))
   ((and (>= keysym ?a) (<= keysym ?z)) (- keysym (1- ?a)))
   ((and (>= keysym ?A) (<= keysym ?Z)) (- keysym (1- ?A)))
   (t nil)))

(defun emacs-command-loop-normalize-key-event (keysym mods unicode &rest plist)
  "Return a command-loop event for raw KEYSYM, MODS, and UNICODE.
PLIST accepts `:named-events', an alist mapping integer keysyms to
command-loop events, and `:control-mask', the transport-specific modifier
bit for Control.  Return nil when the raw event has no handled mapping."
  (let* ((named-events (plist-get plist :named-events))
         (control-mask (plist-get plist :control-mask))
         (mods (or mods 0))
         (unicode (or unicode 0))
         (ctrl (and control-mask
                    (= (logand mods control-mask) control-mask)))
         (named (assq keysym named-events)))
    (cond
     (named (cdr named))
     (ctrl (emacs-command-loop--control-byte keysym unicode))
     ((and (> unicode 0)
           (>= unicode 32)
           (< unicode 127))
      unicode)
     (t nil))))

(defun emacs-command-loop-key-dispatch-lane (&rest plist)
  "Return the frontend lane that should consume the current key event.
PLIST accepts pending-state booleans `:minibuffer-active',
`:isearch-active', `:query-replace-pending', `:describe-key-pending',
`:register-pending-op', and `:quoted-insert-pending'.  For electric-pair
eligibility it accepts `:event', `:pending-prefix', `:electric-pair-p',
`:electric-open-pairs', `:electric-close-set', and `:read-only-p'."
  (let ((event (plist-get plist :event))
        (pending-prefix (plist-get plist :pending-prefix)))
    (cond
     ((plist-get plist :minibuffer-active) 'minibuffer)
     ((plist-get plist :isearch-active) 'isearch)
     ((plist-get plist :query-replace-pending) 'query-replace)
     ((plist-get plist :describe-key-pending) 'describe-key)
     ((plist-get plist :register-pending-op) 'register)
     ((plist-get plist :quoted-insert-pending) 'quoted-insert)
     ((and (plist-get plist :electric-pair-p)
           (null pending-prefix)
           (integerp event)
           (or (assq event (plist-get plist :electric-open-pairs))
               (memq event (plist-get plist :electric-close-set)))
           (not (plist-get plist :read-only-p)))
      'electric-pair)
     (t 'keymap))))

(defun emacs-command-loop-keyboard-quit-state (&rest plist)
  "Return a frontend-neutral state reset plan for `keyboard-quit'.
PLIST accepts booleans for `:minibuffer-active', `:isearch-active',
`:query-replace-pending', `:describe-key-pending',
`:register-pending-op', `:quoted-insert-pending', `:mark-active', and
`:pending-prefix'.  The result contains `:clear', a list of state symbols,
and `:message', the echo/status text."
  (let (clear)
    (dolist (entry '((:minibuffer-active . minibuffer)
                     (:isearch-active . isearch)
                     (:query-replace-pending . query-replace)
                     (:describe-key-pending . describe-key)
                     (:register-pending-op . register)
                     (:quoted-insert-pending . quoted-insert)
                     (:mark-active . mark)
                     (:pending-prefix . prefix)))
      (when (plist-get plist (car entry))
        (push (cdr entry) clear)))
    (list :clear (nreverse clear)
          :message "Quit")))

(defconst emacs-command-loop-basic-edit-key-bindings
  `((13 . newline)
    (return . newline)
    (10 . newline)
    (linefeed . newline)
    (backspace . delete-backward-char)
    (127 . delete-backward-char)
    (left . backward-char)
    (right . forward-char)
    (up . previous-line)
    (down . next-line)
    (,(string-to-char "\C-a") . beginning-of-line)
    (,(string-to-char "\C-e") . end-of-line)
    (,(string-to-char "\C-f") . forward-char)
    (,(string-to-char "\C-b") . backward-char)
    (,(string-to-char "\C-n") . next-line)
    (,(string-to-char "\C-p") . previous-line)
    (,(string-to-char "\C-d") . delete-char)
    (,(string-to-char "\C-k") . kill-line)
    (,(string-to-char "\C-y") . yank)
    (31 . undo)
    (,(string-to-char "\C-s") . isearch-forward)
    (,(string-to-char "\C-r") . isearch-backward)
    (,(string-to-char "\C-v") . scroll-up)
    (,(logior 134217728 ?v) . scroll-down)
    (,(logior 134217728 ?f) . forward-word)
    (,(logior 134217728 ?b) . backward-word)
    (,(logior 134217728 ?w) . kill-ring-save)
    (,(logior 134217728 ?<) . beginning-of-buffer)
    (,(logior 134217728 ?>) . end-of-buffer)
    (,(logior 134217728 ?%) . query-replace))
  "Frontend-neutral key bindings for basic editing and motion.")

(defun emacs-command-loop--define-key (keymap key def &optional define-key-fn)
  "Bind KEY to DEF in KEYMAP using DEFINE-KEY-FN or an available key API."
  (cond
   (define-key-fn
    (funcall define-key-fn keymap key def))
   ((fboundp 'define-key)
    (define-key keymap key def))
   ((fboundp 'emacs-keymap-define-key)
    (emacs-keymap-define-key keymap key def))))

(defun emacs-command-loop--bind-key
    (keymap key def &optional define-key-fn slot-vector)
  "Bind KEY to DEF in KEYMAP using the full-keymap fast path when possible.
When a custom DEFINE-KEY-FN is supplied, honor it even when SLOT-VECTOR is
available."
  (if (and slot-vector
           (vectorp key)
           (= (length key) 1)
           (integerp (aref key 0))
           (>= (aref key 0) 0)
           (< (aref key 0) (length slot-vector)))
      (cond
       (define-key-fn
        (funcall define-key-fn keymap key def))
       ((fboundp 'emacs-keymap-define-key-fast)
        (emacs-keymap-define-key-fast keymap key def slot-vector))
       (t
        (aset slot-vector (aref key 0) def)
        def))
    (emacs-command-loop--define-key keymap key def define-key-fn)))

(defun emacs-command-loop-install-basic-edit-key-bindings (keymap &rest plist)
  "Install basic frontend edit bindings into KEYMAP.
PLIST accepts `:define-key', `:slot-vector', `:command-bound-p',
`:include-printable', and `:bindings'.  `:slot-vector' enables direct
integer-key fast paths for full-keymap frontends while preserving the same
binding spec."
  (let ((define-key-fn (plist-get plist :define-key))
        (slot-vector (plist-get plist :slot-vector))
        (command-bound-p (or (plist-get plist :command-bound-p)
                             (lambda (command)
                               (or (not (symbolp command))
                                   (fboundp command)))))
        (include-printable
         (if (memq :include-printable plist)
             (plist-get plist :include-printable)
           t))
        (bindings (or (plist-get plist :bindings)
                      emacs-command-loop-basic-edit-key-bindings)))
    (when (and include-printable
               (funcall command-bound-p 'self-insert-command))
      (let ((c 32))
        (while (<= c 126)
          (emacs-command-loop--bind-key
           keymap (vector c) 'self-insert-command define-key-fn slot-vector)
          (setq c (1+ c)))))
    (dolist (binding bindings)
      (let ((key (car binding))
            (command (cdr binding)))
        (when (funcall command-bound-p command)
          (emacs-command-loop--bind-key
           keymap (vector key) command define-key-fn slot-vector))))
    keymap))

;;;###autoload
(defun emacs-command-loop-build-standard-keymap (&rest plist)
  "Build a reusable command-loop standard keymap.
PLIST accepts `:make-full-keymap', `:make-sparse-keymap', `:slot-vector',
`:define-key', `:command-bound-p', `:help-command-bound-p',
`:quit-command', `:c-x-command-alist', `:c-x-extra-bindings',
`:extra-bindings',
`:help-command-alist', and `:help-prefix-keys'.  Return the top-level
keymap.  Concrete frontends own the command symbols; this helper owns the
common layout and installer ordering."
  (let* ((make-full-keymap
          (or (plist-get plist :make-full-keymap)
              (and (fboundp 'make-keymap) #'make-keymap)
              (and (fboundp 'make-sparse-keymap) #'make-sparse-keymap)
              (lambda () (list 'keymap))))
         (make-sparse-keymap
          (or (plist-get plist :make-sparse-keymap)
              (and (fboundp 'make-sparse-keymap) #'make-sparse-keymap)
              make-full-keymap))
         (slot-vector-fn (plist-get plist :slot-vector))
         (define-key-fn (plist-get plist :define-key))
         (command-bound-p
          (or (plist-get plist :command-bound-p)
              (lambda (command)
                (or (not (symbolp command))
                    (fboundp command)))))
         (help-command-bound-p
          (or (plist-get plist :help-command-bound-p)
              command-bound-p))
         (quit-command (plist-get plist :quit-command))
         (keyboard-quit-command
          (if (memq :keyboard-quit-command plist)
              (plist-get plist :keyboard-quit-command)
            'keyboard-quit))
         (c-x-command-alist (plist-get plist :c-x-command-alist))
         (c-x-extra-bindings (plist-get plist :c-x-extra-bindings))
         (extra-bindings (plist-get plist :extra-bindings))
         (help-command-alist (plist-get plist :help-command-alist))
         (help-prefix-keys
          (or (plist-get plist :help-prefix-keys)
              (list (string-to-char "\C-h") 'backspace)))
         (main (funcall make-full-keymap))
         (main-vec (and slot-vector-fn (funcall slot-vector-fn main)))
         (ctl-x-map (funcall make-full-keymap))
         (ctl-x-vec (and slot-vector-fn (funcall slot-vector-fn ctl-x-map)))
         (ctl-c-map (funcall make-full-keymap))
         (ctl-c-vec (and slot-vector-fn (funcall slot-vector-fn ctl-c-map))))
    (when quit-command
      (emacs-command-loop--bind-key
       main (vector (string-to-char "\C-x")) ctl-x-map define-key-fn main-vec)
      (emacs-command-loop--bind-key
       main (vector (string-to-char "\C-c")) ctl-c-map define-key-fn main-vec)
      (emacs-command-loop--bind-key
       ctl-x-map (vector (string-to-char "\C-c"))
       quit-command define-key-fn ctl-x-vec)
      (emacs-command-loop--bind-key
       ctl-c-map (vector (string-to-char "\C-q"))
       quit-command define-key-fn ctl-c-vec))
    (when (and keyboard-quit-command
               (funcall command-bound-p keyboard-quit-command))
      (emacs-command-loop--bind-key
       main (vector (string-to-char "\C-g"))
       keyboard-quit-command define-key-fn main-vec))
    (emacs-command-loop-install-basic-edit-key-bindings
     main
     :define-key define-key-fn
     :slot-vector main-vec
     :command-bound-p command-bound-p)
    (when c-x-command-alist
      (emacs-command-loop-install-c-x-prefix-key-bindings
       ctl-x-map
       c-x-command-alist
       :define-key define-key-fn
       :slot-vector ctl-x-vec
       :command-bound-p command-bound-p))
    (dolist (binding c-x-extra-bindings)
      (emacs-command-loop--bind-key
       ctl-x-map (car binding) (cdr binding) define-key-fn ctl-x-vec))
    (dolist (binding extra-bindings)
      (emacs-command-loop--bind-key
       main (car binding) (cdr binding) define-key-fn main-vec))
    (when help-command-alist
      (let ((help-map (funcall make-sparse-keymap)))
        (emacs-command-loop-install-help-prefix-key-bindings
         help-map
         help-command-alist
         :define-key define-key-fn
         :command-bound-p help-command-bound-p)
        (dolist (key help-prefix-keys)
          (emacs-command-loop--bind-key
           main (vector key) help-map define-key-fn main-vec))))
    main))

;;;###autoload
(defun emacs-command-loop-ensure-keymap-bindings (&rest plist)
  "Ensure required key bindings exist, rebuilding through callbacks.
PLIST accepts `:keymap', `:required-bindings', `:lookup-key',
`:clear-keymap', and `:init-keymap'.  `:required-bindings' is an alist of
\(KEY-VECTOR . COMMAND).  A missing keymap or a loaded command whose
binding does not match triggers `:clear-keymap' followed by `:init-keymap'."
  (let* ((keymap (plist-get plist :keymap))
         (required-bindings (plist-get plist :required-bindings))
         (lookup-key-fn (or (plist-get plist :lookup-key)
                            (and (fboundp 'lookup-key) #'lookup-key)))
         (clear-keymap (plist-get plist :clear-keymap))
         (init-keymap (plist-get plist :init-keymap))
         (needs-rebuild (null keymap)))
    (dolist (binding required-bindings)
      (let ((key (car binding))
            (command (cdr binding)))
        (when (and (not needs-rebuild)
                   lookup-key-fn
                   (or (not (symbolp command))
                       (fboundp command))
                   (not (eq (funcall lookup-key-fn keymap key)
                            command)))
          (setq needs-rebuild t))))
    (if needs-rebuild
        (progn
          (when clear-keymap
            (funcall clear-keymap))
          (and init-keymap
               (funcall init-keymap)))
      keymap)))

(defconst emacs-command-loop-c-x-prefix-key-bindings
  `((,(string-to-char "\C-f") . find-file)
    (,(string-to-char "\C-s") . save-buffer)
    (?b . switch-to-buffer)
    (,(string-to-char "\C-b") . list-buffers)
    (?k . kill-buffer)
    (,(string-to-char "\C-c") . quit)
    (?2 . split-window-below)
    (?3 . split-window-right)
    (?0 . delete-window)
    (?1 . delete-other-windows)
    (?o . other-window))
  "Frontend-neutral C-x prefix key slots.
Each entry is `(KEY . SLOT)', where SLOT is resolved through a frontend
command alist by `emacs-command-loop-install-c-x-prefix-key-bindings'.")

(defun emacs-command-loop-install-c-x-prefix-key-bindings
    (keymap command-alist &rest plist)
  "Install common C-x prefix bindings into KEYMAP.
COMMAND-ALIST maps semantic slots from
`emacs-command-loop-c-x-prefix-key-bindings' to frontend command symbols.
PLIST accepts `:define-key', `:slot-vector', `:command-bound-p', and
`:bindings'.  Return KEYMAP."
  (let ((define-key-fn (plist-get plist :define-key))
        (slot-vector (plist-get plist :slot-vector))
        (command-bound-p (or (plist-get plist :command-bound-p)
                             (lambda (command)
                               (or (not (symbolp command))
                                   (fboundp command)))))
        (bindings (or (plist-get plist :bindings)
                      emacs-command-loop-c-x-prefix-key-bindings)))
    (dolist (binding bindings)
      (let* ((key (car binding))
             (slot (cdr binding))
             (command (cdr (assq slot command-alist))))
        (when (and command (funcall command-bound-p command))
          (emacs-command-loop--bind-key
           keymap (vector key) command define-key-fn slot-vector))))
    keymap))

(defconst emacs-command-loop-help-prefix-key-bindings
  '((?k . describe-key)
    (?b . describe-bindings)
    (?f . describe-function)
    (?v . describe-variable)
    (?a . apropos))
  "Frontend-neutral C-h prefix key slots.
Each entry is `(KEY . SLOT)', where SLOT is resolved through a frontend
command alist by `emacs-command-loop-install-help-prefix-key-bindings'.")

(defun emacs-command-loop-install-help-prefix-key-bindings
    (keymap command-alist &rest plist)
  "Install common C-h help prefix bindings into KEYMAP.
COMMAND-ALIST maps semantic slots from
`emacs-command-loop-help-prefix-key-bindings' to frontend command symbols.
PLIST accepts `:define-key', `:slot-vector', `:command-bound-p', and
`:bindings'.  Return KEYMAP."
  (let ((define-key-fn (plist-get plist :define-key))
        (slot-vector (plist-get plist :slot-vector))
        (command-bound-p (or (plist-get plist :command-bound-p)
                             (lambda (command)
                               (or (not (symbolp command))
                                   (fboundp command)))))
        (bindings (or (plist-get plist :bindings)
                      emacs-command-loop-help-prefix-key-bindings)))
    (dolist (binding bindings)
      (let* ((key (car binding))
             (slot (cdr binding))
             (command (cdr (assq slot command-alist))))
        (when (and command (funcall command-bound-p command))
          (emacs-command-loop--bind-key
           keymap (vector key) command define-key-fn slot-vector))))
    keymap))

(defun emacs-command-loop-key-dispatch-read-only-blocked-p
    (binding read-only-p blocked-commands &optional blocked-p)
  "Return non-nil when BINDING should be rejected in a read-only buffer.
READ-ONLY-P is the frontend's current buffer read-only state.
BLOCKED-COMMANDS is a list of command symbols.  BLOCKED-P is an optional
predicate called with BINDING for dynamic policy extensions."
  (and read-only-p
       (or (memq binding blocked-commands)
           (and blocked-p (funcall blocked-p binding)))))

(defun emacs-command-loop-key-dispatch-recording-p
    (recording-p binding excluded-commands)
  "Return non-nil when a key sequence for BINDING should be macro-recorded.
RECORDING-P is the frontend's active macro-recording flag.  EXCLUDED-COMMANDS
is a list of command symbols that should not be recorded."
  (and recording-p
       (not (memq binding excluded-commands))))

(defun emacs-command-loop-key-dispatch-execution-kind
    (binding event &rest plist)
  "Return the frontend execution kind for BINDING and EVENT.
PLIST accepts `:inline-edit-commands', an alist mapping command symbols to
kind symbols, and `:direct-command-p', a predicate for commands the frontend
can run directly.  Return one of the inline kinds, `direct-funcall', or
`fallback'.  The `self-insert' inline kind is selected only for character
events."
  (let* ((inline-edit-commands (plist-get plist :inline-edit-commands))
         (direct-command-p (or (plist-get plist :direct-command-p)
                               (lambda (command)
                                 (and (symbolp command)
                                      (fboundp command)))))
         (inline (assq binding inline-edit-commands))
         (kind (cdr inline)))
    (cond
     ((and (eq kind 'self-insert)
           ;; The inline insertion ignores a prefix argument.
           (not (bound-and-true-p prefix-arg))
           (not (bound-and-true-p emacs-command-loop--prefix-arg))
           (integerp event)
           (>= event 32)
           (< event #x110000))
      kind)
     ((and kind (not (eq kind 'self-insert)))
      kind)
     ((funcall direct-command-p binding) 'direct-funcall)
     (t 'fallback))))

(defun emacs-command-loop-key-dispatch-direct-command-p
    (binding direct-commands)
  "Return non-nil when BINDING is a member of DIRECT-COMMANDS.
This shared predicate lets concrete frontends keep their direct command set
as data while the command-loop layer owns the membership policy."
  (memq binding direct-commands))

(defun emacs-command-loop-key-dispatch-error-message (error-data)
  "Return a display-safe message string for ERROR-DATA."
  (condition-case _
      (error-message-string error-data)
    (error (format "%S" error-data))))

(defun emacs-command-loop-key-dispatch-direct-funcall (command &rest plist)
  "Run COMMAND with `funcall' and return a dispatch result plist.
PLIST accepts `:buffer' to run inside a buffer and `:record-last-command-p'
to control whether `emacs-command-loop--last-command' is updated.  The
default is to record COMMAND as the last command even when COMMAND signals,
matching frontend direct-dispatch bookkeeping."
  (let ((buffer (plist-get plist :buffer))
        (record-last-command-p
         (if (memq :record-last-command-p plist)
             (plist-get plist :record-last-command-p)
           t))
        value error-data)
    (condition-case err
        (setq value
              (if buffer
                  (with-current-buffer buffer
                    (funcall command))
                (funcall command)))
      (error
       (setq error-data err)))
    (when record-last-command-p
      (setq emacs-command-loop--last-command command))
    (if error-data
        (list :command command
              :ok nil
              :error error-data
              :message
              (emacs-command-loop-key-dispatch-error-message error-data))
      (list :command command
            :ok t
            :value value))))

(defconst emacs-command-loop-key-dispatch-inline-command-alist
  '((self-insert . self-insert-command)
    (delete-backward-char . delete-backward-char)
    (kill-line . kill-line)
    (yank . yank))
  "Mapping from frontend inline edit kinds to command symbols.")

(defun emacs-command-loop-key-dispatch-inline-command (kind &optional alist)
  "Return the command symbol represented by inline edit KIND.
ALIST defaults to `emacs-command-loop-key-dispatch-inline-command-alist'."
  (cdr (assq kind
             (or alist
                 emacs-command-loop-key-dispatch-inline-command-alist))))

(defun emacs-command-loop-key-dispatch-record-inline-command
    (kind &optional alist)
  "Record inline edit KIND as `emacs-command-loop--last-command'.
Return the command symbol recorded, or nil when KIND has no mapping."
  (let ((command
         (emacs-command-loop-key-dispatch-inline-command kind alist)))
    (when command
      (setq emacs-command-loop--last-command command))
    command))

(defun emacs-command-loop-key-dispatch-run-inline-edit
    (kind edit-fn apply-fn &rest plist)
  "Run a frontend inline edit KIND through EDIT-FN and APPLY-FN.
EDIT-FN returns a frontend edit-result plist.  APPLY-FN consumes that edit
result, typically updating frontend caches.  PLIST accepts `:buffer' to run
EDIT-FN inside a buffer and `:inline-command-alist' to override the
kind-to-command mapping used for last-command bookkeeping.  Return a plist
with `:kind', `:command', and `:edit'."
  (let* ((buffer (plist-get plist :buffer))
         (edit (if buffer
                   (with-current-buffer buffer
                     (funcall edit-fn))
                 (funcall edit-fn)))
         (apply-result (funcall apply-fn edit))
         (command
          (emacs-command-loop-key-dispatch-record-inline-command
           kind (plist-get plist :inline-command-alist))))
    (list :kind kind
          :command command
          :edit edit
          :apply-result apply-result)))

(defun emacs-command-loop-key-dispatch-run-inline-kind
    (kind edit-alist apply-fn &rest plist)
  "Run inline edit KIND through EDIT-ALIST and APPLY-FN.
EDIT-ALIST maps inline edit kinds to edit functions.  Return nil when KIND
has no EDIT-ALIST entry; otherwise return the
`emacs-command-loop-key-dispatch-run-inline-edit' result plist.  PLIST is
forwarded to `emacs-command-loop-key-dispatch-run-inline-edit'."
  (let ((edit-fn (cdr (assq kind edit-alist))))
    (when edit-fn
      (apply #'emacs-command-loop-key-dispatch-run-inline-edit
             kind edit-fn apply-fn plist))))

(defun emacs-command-loop-key-dispatch-run-self-insert
    (key edit-fn apply-fn &rest plist)
  "Run direct self-insert KEY through EDIT-FN and APPLY-FN.
EDIT-FN is called with no arguments and should perform the actual edit.
APPLY-FN receives the edit-result plist.  The return value is the
`:apply-result' from `emacs-command-loop-key-dispatch-run-inline-edit'."
  (plist-get
   (apply #'emacs-command-loop-key-dispatch-run-inline-edit
          'self-insert
          edit-fn
          apply-fn
          :event key
          plist)
   :apply-result))

(defvar emacs-command-loop-command-serial 0
  "Number of commands the shared command loop has started.
Printing to the echo area appends only within one command, as GNU does.")

(defun emacs-command-loop-safe-run-hooks (hook)
  "Run HOOK's functions as keyboard.c safe_run_hooks does.
An error in one function is reported as \"Error in HOOK (FUN): ERR\",
that function is removed from the hook (buffer-local part first, then
the default value), and the remaining functions still run.  A broken
`pre-command-hook' function must never end the editor."
  (when (and (boundp hook) (symbol-value hook))
    (let ((run (lambda (fun)
                 (condition-case err
                     (funcall fun)
                   (error
                    (when (fboundp 'message)
                      (message "Error in %s (%S): %S" hook fun err))
                    (let ((local (symbol-value hook)))
                      (if (and (listp local) (memq fun local))
                          (set hook (remq fun local))
                        (when (default-boundp hook)
                          (let ((global (default-value hook)))
                            (when (and (listp global) (memq fun global))
                              (set-default hook (remq fun global)))))))))
                 nil)))
      (if (fboundp 'run-hook-wrapped)
          (run-hook-wrapped hook run)
        (let ((value (symbol-value hook)))
          (dolist (fun (if (functionp value) (list value) value))
            (if (eq fun t)
                (when (default-boundp hook)
                  (let ((global (default-value hook)))
                    (dolist (g (if (functionp global) (list global) global))
                      (funcall run g))))
              (funcall run fun))))))))

(defun emacs-command-loop-key-dispatch-run-plan (plan &rest plist)
  "Run a key dispatch PLAN produced by `emacs-command-loop-key-dispatch-plan'.
PLIST accepts frontend callbacks:

`:set-prefix' receives the next prefix vector.
`:set-last-command-event' receives the command event when one is known.
`:run-self-insert' receives EVENT and PLAN, returning the new point.
`:after-self-insert' receives POINT and PLAN after inline self-insert.
`:run-inline-kind' receives EXECUTION-KIND, EVENT, and PLAN for non-self
inline edit commands, returning the new point.
`:after-inline-kind' receives EXECUTION-KIND, POINT, and PLAN after a
non-self inline edit command.
`:command-execute' receives fallback command symbols.
`:direct-command-p' decides whether a command can run via direct funcall.
`:run-direct-command' receives COMMAND and PLAN, returning a direct dispatch
plist compatible with `emacs-command-loop-key-dispatch-direct-funcall'.
`:after-direct-command' receives COMMAND, DISPATCH, and PLAN after direct
dispatch.
`:after-command' receives POINT and PLAN after command-like dispatch.
`:on-quit', `:on-error', `:on-self-insert-error', and `:on-direct-error'
receive exceptional or failed direct-dispatch state.

Return a plist describing the dispatch status."
  (let* ((emacs-edit--pure-buffer-context
          (and (fboundp 'nelisp-ec-current-buffer)
               (nelisp-ec-current-buffer)))
         (kind (plist-get plan :kind))
         (binding (plist-get plan :binding))
         (event (plist-get plan :event))
         (set-prefix (plist-get plist :set-prefix))
         (set-last-command-event (plist-get plist :set-last-command-event))
         (run-self-insert (plist-get plist :run-self-insert))
         (after-self-insert (plist-get plist :after-self-insert))
         (run-inline-kind (plist-get plist :run-inline-kind))
         (after-inline-kind (plist-get plist :after-inline-kind))
         (after-command (plist-get plist :after-command))
         (on-quit (plist-get plist :on-quit))
         (on-error (plist-get plist :on-error))
         (on-self-insert-error (or (plist-get plist :on-self-insert-error)
                                   on-error))
         (on-direct-error (plist-get plist :on-direct-error))
         (command-execute (plist-get plist :command-execute))
         (run-direct-command (plist-get plist :run-direct-command))
         (after-direct-command (plist-get plist :after-direct-command))
         (inline-edit-commands (plist-get plist :inline-edit-commands))
         (direct-command-p (plist-get plist :direct-command-p))
         (source-event (plist-get plist :source-event)))
    (when (memq kind '(self-insert command))
      (setq emacs-command-loop-command-serial
            (1+ emacs-command-loop-command-serial))
      (emacs-command-loop-set-this-command binding)
      ;; keyboard.c: `this-command-keys' holds the sequence that invoked
      ;; the command while its hooks and body run (isearch's
      ;; pre-command hook reads it).
      (let ((sequence (plist-get plan :sequence)))
        (when (and (vectorp sequence) (> (length sequence) 0))
          (emacs-command-loop-clear-this-command-keys)
          (mapc #'emacs-command-loop-record-key sequence)))
      (when (fboundp 'message) (message nil))
      (emacs-command-loop-safe-run-hooks 'pre-command-hook)
      (emacs-command-loop--undo-before-command))
    (prog1
        (cond
     ((eq kind 'self-insert)
      (when set-prefix
        (funcall set-prefix []))
      (when (and set-last-command-event event)
        (funcall set-last-command-event event))
      (let ((point-after nil)
            (status 'self-insert))
        (condition-case err
            (progn
              (setq point-after
                    (and run-self-insert
                         (funcall run-self-insert event plan)))
              (when after-self-insert
                (funcall after-self-insert point-after plan)))
          (quit
           (setq status 'quit)
           (when on-quit
             (funcall on-quit)))
          (error
           (setq status 'error)
           (when on-self-insert-error
             (funcall on-self-insert-error binding err))))
        (when after-command
          (funcall after-command point-after plan))
        (list :status status
              :kind kind
              :binding binding
              :point point-after
              :plan plan)))
     ((eq kind 'prefix)
      (when set-prefix
        (funcall set-prefix (plist-get plan :next-prefix)))
      (list :status 'prefix
            :kind kind
            :binding binding
            :prefix (plist-get plan :next-prefix)
            :plan plan))
     ((eq kind 'command)
      (when set-prefix
        (funcall set-prefix []))
      (let ((command-event
             (emacs-command-loop-key-source-command-event source-event)))
        (when (and set-last-command-event command-event)
          (funcall set-last-command-event command-event)))
      (let ((point-after nil)
            (status 'command)
            (execution-kind
             (apply #'emacs-command-loop-key-dispatch-execution-kind
                    binding event
                    (append
                     (and inline-edit-commands
                          (list :inline-edit-commands inline-edit-commands))
                     (and direct-command-p
                          (list :direct-command-p direct-command-p))))))
        (condition-case err
            (cond
             ((eq execution-kind 'self-insert)
              (setq point-after
                    (and run-self-insert
                         (funcall run-self-insert event plan)))
              (when after-self-insert
                (funcall after-self-insert point-after plan)))
             ((and run-inline-kind
                   (not (memq execution-kind '(direct-funcall fallback))))
              (setq point-after
                    (funcall run-inline-kind execution-kind event plan))
              (when after-inline-kind
                (funcall after-inline-kind execution-kind point-after plan)))
             ((eq execution-kind 'direct-funcall)
              (let ((dispatch
                     (if run-direct-command
                         (funcall run-direct-command binding plan)
                       (emacs-command-loop-key-dispatch-direct-funcall
                        binding))))
                (unless (plist-get dispatch :ok)
                  (setq status 'direct-error)
                  (when on-direct-error
                    (funcall on-direct-error binding dispatch)))
                (when after-direct-command
                  (funcall after-direct-command binding dispatch plan))))
             (command-execute
              (funcall command-execute binding))
             (t
              (setq status 'missing-command-execute)))
          (quit
           (setq status 'quit)
           (when on-quit
             (funcall on-quit)))
          (error
           (setq status 'error)
           (when on-error
             (funcall on-error binding err))))
        (when after-command
          (funcall after-command point-after plan))
        (list :status status
              :kind kind
              :binding binding
              :execution-kind execution-kind
              :point point-after
              :plan plan)))
     (t
      (when set-prefix
        (funcall set-prefix []))
      (list :status 'unbound
            :kind kind
            :binding binding
            :plan plan)))
      (when (memq kind '(self-insert command))
        (setq emacs-command-loop--last-command binding)
        (when (boundp 'last-command) (setq last-command binding))
        (emacs-command-loop-safe-run-hooks 'post-command-hook)))))

;; GNU undo boundaries (keyboard.c command_loop_1 + simple.el): after
;; `pre-command-hook' and right before running each command, the loop calls
;; `undo-auto--add-boundary' for the changes of the previous command (and of
;; timers/filters since); `self-insert-command' and `delete-char' call
;; `undo-auto-amalgamate'.  Buffers are registered as changed by the undo
;; recorders (`files--note-undoable-change', insdel.c run_undoable_change).
;; As a fallback for edits recorded by a path that does not notify, the
;; previous command's buffer also counts when its undo list head moved.
(defvar undo-auto--undoably-changed-buffers)
(defvar emacs-command-loop--undo-last nil
  "(BUFFER . UNDO-LIST) when the previous command started, or nil.")

(defun emacs-command-loop--undo-before-command ()
  "Add GNU's undo boundaries for the changes since the previous command."
  (when (fboundp 'undo-auto--add-boundary)
    (condition-case nil
        (let ((last emacs-command-loop--undo-last))
          (when (and last (buffer-live-p (car last))
                     (boundp 'undo-auto--undoably-changed-buffers)
                     (not (memq (car last) undo-auto--undoably-changed-buffers)))
            (let ((list (buffer-local-value 'buffer-undo-list (car last))))
              (unless (or (eq list t) (eq list (cdr last)))
                (push (car last) undo-auto--undoably-changed-buffers))))
          (undo-auto--add-boundary))
      (error nil)))
  (setq emacs-command-loop--undo-last
        (cons (current-buffer) (and (boundp 'buffer-undo-list) buffer-undo-list))))

(defun emacs-command-loop-menu-action-command (action command-alist)
  "Return the command symbol mapped from menu ACTION.
COMMAND-ALIST maps string action names to command symbols.  Return nil when
ACTION is not present or does not map to a symbol."
  (let ((entry (and (stringp action)
                    (assoc action command-alist))))
    (and (symbolp (cdr entry))
         (cdr entry))))

(defun emacs-command-loop-run-menu-action-command
    (action command-alist &rest plist)
  "Run menu ACTION through COMMAND-ALIST and return a result plist.
COMMAND-ALIST maps string action names to command symbols.  PLIST accepts
`:call-interactively', a function called with the resolved command.  The
default is `call-interactively'.  Return nil when ACTION is not mapped."
  (let ((command
         (emacs-command-loop-menu-action-command action command-alist)))
    (when command
      (let ((caller (or (plist-get plist :call-interactively)
                        #'call-interactively)))
        (list :action action
              :command command
              :value (funcall caller command))))))

(defun emacs-command-loop-command-name-symbol (name &rest plist)
  "Return the command symbol represented by NAME.
NAME may be a string or symbol.  Empty string input returns nil.  PLIST
accepts `:prefer-prefix', a string prepended to string input when that
prefixed symbol is callable; `:callable-p', a predicate for testing
candidate symbols, defaulting to `fboundp'; and `:allow-unbound', which
returns the unprefixed symbol when no callable candidate exists."
  (let* ((name-string
          (cond
           ((stringp name) name)
           ((symbolp name) (symbol-name name))
           (t nil)))
         (callable-p (or (plist-get plist :callable-p) #'fboundp))
         (prefer-prefix (plist-get plist :prefer-prefix))
         (allow-unbound (plist-get plist :allow-unbound)))
    (when (and name-string (> (length name-string) 0))
      (let* ((short (intern name-string))
             (prefixed
              (and (stringp prefer-prefix)
                   (> (length prefer-prefix) 0)
                   (intern (concat prefer-prefix name-string)))))
        (cond
         ((and prefixed (funcall callable-p prefixed)) prefixed)
         ((funcall callable-p short) short)
         (allow-unbound short)
         (t nil))))))

(defvar emacs-command-loop-command-feature-hints nil
  "Alist mapping command symbols to features that may provide them.")

(defun emacs-command-loop-ensure-command (command &rest plist)
  "Try to make COMMAND callable and return non-nil when it is a command.
PLIST accepts `:feature-alist' and `:message-function'.  FEATURE-ALIST
maps command symbols to features.  When COMMAND is not currently fbound,
the matching feature is required before the final command check."
  (let* ((feature-alist (or (plist-get plist :feature-alist)
                            emacs-command-loop-command-feature-hints))
         (message-function (plist-get plist :message-function))
         (feature (cdr (assq command feature-alist))))
    (when (and feature (not (fboundp command)))
      (condition-case err
          (require feature)
        (error
         (when message-function
           (funcall message-function
                    "M-x %S load failed: %S" command err))))))
    (and (fboundp command)
         (or (not (fboundp 'commandp))
             (commandp command))))

(defun emacs-command-loop-dispatch-command-with-handlers
    (command handlers &rest plist)
  "Dispatch COMMAND through HANDLERS or generic command execution.
HANDLERS is an alist mapping command symbols to zero-argument functions.
PLIST accepts:

- `:ensure-command', a predicate called with COMMAND;
- `:call-command', a function called with COMMAND for generic commands;
- `:after-command', a function called after generic command execution;
- `:message-function', a printf-like function used for unsupported
  command messages.

Return the selected handler or generic command result.  Return nil when
COMMAND is unsupported."
  (let ((handler (cdr (assq command handlers)))
        (ensure-command (or (plist-get plist :ensure-command)
                            #'emacs-command-loop-ensure-command))
        (call-command (or (plist-get plist :call-command)
                          #'command-execute))
        (after-command (plist-get plist :after-command))
        (message-function (plist-get plist :message-function)))
    (cond
     (handler
      (funcall handler))
     ((funcall ensure-command command)
      (let ((result (funcall call-command command)))
        (when after-command
          (funcall after-command command result))
        result))
     (t
      (when message-function
        (funcall message-function "M-x %S is not a command" command))
      nil))))

(defun emacs-command-loop-run-extended-command (&rest plist)
  "Read and dispatch an extended command.
PLIST accepts:

- `:read-string', a function called with `:prompt';
- `:prompt', the prompt string, defaulting to \"M-x \";
- `:command-name', an already-read command name for direct callers;
- `:dispatch-command', a function called with the resolved command;
- `:handlers', `:ensure-command', `:call-command', and `:after-command',
  passed to `emacs-command-loop-dispatch-command-with-handlers';
- `:message-function', a printf-like function for diagnostics;
- `:unbound-function', a function called with the raw name when no command
  can be resolved;
- `:allow-unbound', whether unresolved names still intern to symbols.

Return the dispatched command result, or nil when no command is read or
the command cannot be dispatched."
  (let* ((prompt (or (plist-get plist :prompt) "M-x "))
         (read-string (plist-get plist :read-string))
         (name (if (memq :command-name plist)
                   (plist-get plist :command-name)
                 (if read-string
                     (funcall read-string prompt)
                   (signal 'wrong-type-argument
                           (list 'functionp read-string)))))
         (message-function (plist-get plist :message-function))
         (command
          (emacs-command-loop-command-name-symbol
           name
           :prefer-prefix (plist-get plist :prefer-prefix)
           :callable-p (plist-get plist :callable-p)
           :allow-unbound (or (plist-get plist :allow-unbound)
                              (not (memq :allow-unbound plist))))))
    (cond
     ((null command)
      (let ((unbound-function (plist-get plist :unbound-function)))
        (when unbound-function
          (funcall unbound-function name)))
      nil)
     (t
      (condition-case err
          (let ((dispatch-command (plist-get plist :dispatch-command)))
            (if dispatch-command
                (funcall dispatch-command command)
              (emacs-command-loop-dispatch-command-with-handlers
               command
               (plist-get plist :handlers)
               :ensure-command (plist-get plist :ensure-command)
               :call-command (plist-get plist :call-command)
               :after-command (plist-get plist :after-command)
               :message-function message-function)))
        (error
         (when message-function
           (funcall message-function "M-x %S failed: %S" command err))
         nil))))))

(defun emacs-command-loop-repeat-last-command (&rest plist)
  "Repeat the most recent command and return a result plist.
PLIST accepts `:last-command' to override `emacs-command-loop--last-command',
`:repeat-command' for the command implementing repeat itself, `:callable-p',
and `:call-interactively'.  The result contains `:status' and `:command'.
Status is one of `missing-state', `empty', `unbound', or `ok'."
  (let* ((has-explicit-last (memq :last-command plist))
         (command (if has-explicit-last
                      (plist-get plist :last-command)
                    (and (boundp 'emacs-command-loop--last-command)
                         emacs-command-loop--last-command)))
         (repeat-command (plist-get plist :repeat-command))
         (callable-p (or (plist-get plist :callable-p) #'fboundp))
         (caller (or (plist-get plist :call-interactively)
                     #'call-interactively)))
    (cond
     ((and (not has-explicit-last)
           (not (boundp 'emacs-command-loop--last-command)))
      (list :status 'missing-state :command nil))
     ((or (null command)
          (and repeat-command (eq command repeat-command)))
      (list :status 'empty :command command))
     ((not (funcall callable-p command))
      (list :status 'unbound :command command))
     (t
      (list :status 'ok
            :command command
            :value (funcall caller command))))))

(defun emacs-command-loop-key-source-command-event (source-event)
  "Return the integer command event represented by SOURCE-EVENT.
SOURCE-EVENT may be a raw integer event or a frontend key plist.  For key
plists, prefer an integer `:char' value and fall back to an integer `:name'
value.  Return nil when SOURCE-EVENT does not carry an integer command
event."
  (cond
   ((integerp source-event) source-event)
   ((consp source-event)
    (let ((char (plist-get source-event :char))
          (name (plist-get source-event :name)))
      (cond
       ((integerp char) char)
       ((integerp name) name))))
   (t nil)))

(defconst emacs-command-loop-key-dispatch-non-mutating-commands
  '(forward-char backward-char
    forward-word backward-word
    next-line previous-line
    beginning-of-line end-of-line
    beginning-of-buffer end-of-buffer
    keyboard-quit)
  "Commands treated as buffer-text preserving by frontend cache policy.")

(defun emacs-command-loop-key-dispatch-buffer-cache-invalidating-p
    (command &rest plist)
  "Return non-nil when COMMAND should invalidate a frontend buffer cache.
PLIST accepts `:non-mutating-commands' to replace the default command list
and `:extra-non-mutating-commands' to extend it with frontend-local commands."
  (let ((non-mutating
         (append (plist-get plist :extra-non-mutating-commands)
                 (or (plist-get plist :non-mutating-commands)
                     emacs-command-loop-key-dispatch-non-mutating-commands))))
    (and command (not (memq command non-mutating)))))

(defun emacs-command-loop-key-dispatch-undo-boundary-p (command &rest plist)
  "Return non-nil when COMMAND should close the current undo group.
PLIST accepts `:coalesced-undo-commands', a list of commands that should
share an undo group across consecutive dispatches.  By default only
`self-insert-command' is coalesced."
  (let ((coalesced (or (plist-get plist :coalesced-undo-commands)
                       '(self-insert-command))))
    (and command (not (memq command coalesced)))))

(defun emacs-command-loop-key-dispatch-cycle-reset-p (command cycle-command)
  "Return non-nil when COMMAND should reset CYCLE-COMMAND's frontend state."
  (and command (not (eq command cycle-command))))

(defun emacs-command-loop-key-dispatch-post-command-policy
    (command &rest plist)
  "Return frontend post-command policy flags for COMMAND.
The result plist contains `:undo-boundary-p', `:cycle-reset-p', and
`:buffer-cache-invalidating-p'.  PLIST is forwarded to
`emacs-command-loop-key-dispatch-undo-boundary-p' and
`emacs-command-loop-key-dispatch-buffer-cache-invalidating-p', and accepts
`:cycle-command' for cycle-state reset policy."
  (let ((cycle-command (plist-get plist :cycle-command)))
    (list
     :undo-boundary-p
     (apply #'emacs-command-loop-key-dispatch-undo-boundary-p command plist)
     :cycle-reset-p
     (and cycle-command
          (emacs-command-loop-key-dispatch-cycle-reset-p
           command cycle-command))
     :buffer-cache-invalidating-p
     (apply #'emacs-command-loop-key-dispatch-buffer-cache-invalidating-p
            command plist))))

(defun emacs-command-loop-printable-self-insert-p
    (binding key &optional sequence prefix-empty-p)
  "Return non-nil when BINDING/KEY is a printable self-insert dispatch.
SEQUENCE and PREFIX-EMPTY-P are accepted for custom predicate parity.
A pending prefix argument needs the command itself: the inline insertion
inserts one character."
  (ignore sequence prefix-empty-p)
  (and (eq binding 'self-insert-command)
       (not (bound-and-true-p emacs-command-loop--prefix-arg))
       (not (bound-and-true-p prefix-arg))
       (integerp key)
       (>= key 32)
       (or (< key #x7f) (> key #x9f))
       ;; TTY key events are Unicode scalar values after the event
       ;; producer decodes UTF-8.  Restricting this fast dispatch helper
       ;; to ASCII silently discarded every non-ASCII printable key.
       (<= key #x10ffff)
       (not (and (>= key #xd800) (<= key #xdfff)))
       (fboundp 'self-insert-command)))

;;;###autoload
(defun emacs-command-loop-key-dispatch-plan (&rest plist)
  "Return a frontend-neutral key dispatch plan.
PLIST accepts `:events', `:prefix', `:lookup-sequence',
`:lookup-single', `:keymap-p', `:self-insert-p', and
`:fast-self-insert-p'.

The returned plist contains `:kind', `:binding', `:sequence',
`:next-prefix', `:events', `:event', and `:prefix-empty-p'.  `:kind'
is one of `self-insert', `prefix', `command', or `unbound'."
  (let* ((events (or (plist-get plist :events) []))
         (prefix (or (plist-get plist :prefix) []))
         (lookup-sequence (plist-get plist :lookup-sequence))
         (lookup-single (plist-get plist :lookup-single))
         (keymap-p (or (plist-get plist :keymap-p)
                       #'emacs-command-loop-keymap-binding-p))
         (self-insert-p
          (or (plist-get plist :self-insert-p)
              #'emacs-command-loop-printable-self-insert-p))
         (fast-self-insert-p (plist-get plist :fast-self-insert-p))
         (prefix-empty-p (= (length prefix) 0))
         (single-event-p (= (length events) 1))
         (event (and single-event-p (aref events 0)))
         (sequence (vconcat prefix events))
         (binding
          (cond
           ((and fast-self-insert-p
                 prefix-empty-p
                 single-event-p
                 (integerp event)
                 (>= event 32)
                 (< event 127))
            'self-insert-command)
           ((and prefix-empty-p single-event-p lookup-single)
            (funcall lookup-single event))
           (lookup-sequence
            (funcall lookup-sequence sequence))
           (t nil))))
    (cond
     ((and single-event-p
           prefix-empty-p
           (funcall self-insert-p binding event sequence prefix-empty-p))
      (list :kind 'self-insert
            :binding binding
            :sequence sequence
            :next-prefix []
            :events events
            :event event
            :prefix-empty-p prefix-empty-p))
     ((and binding (funcall keymap-p binding))
      (list :kind 'prefix
            :binding binding
            :sequence sequence
            :next-prefix sequence
            :events events
            :event event
            :prefix-empty-p prefix-empty-p))
     (binding
      (list :kind 'command
            :binding binding
            :sequence sequence
            :next-prefix []
            :events events
            :event event
            :prefix-empty-p prefix-empty-p))
     (t
      (list :kind 'unbound
            :binding nil
            :sequence sequence
            :next-prefix []
            :events events
            :event event
            :prefix-empty-p prefix-empty-p)))))

;;;###autoload
(defun emacs-command-loop-gui-replay-key-lines (source dispatch)
  "Replay newline-separated key SOURCE by calling DISPATCH for each key.
Empty lines are ignored.  DISPATCH is called with one key sequence
string at a time, preserving SOURCE order.  Bridge adapters own the
mutable transport state around each dispatch; the command-loop runtime
owns the key-record parsing policy."
  (let ((source (or source ""))
        (index 0)
        (start 0)
        (count 0))
    (while (<= index (length source))
      (if (or (= index (length source))
              (= (aref source index) 10))
          (let ((line (substring source start index)))
            (when (not (equal line ""))
              (funcall dispatch line)
              (setq count (+ count 1)))
            (setq start (+ index 1)))
        nil)
      (setq index (+ index 1)))
    count))

;;;; --- feed helpers ---------------------------------------------------

(defun emacs-command-loop-feed-events (&rest events)
  "Append EVENTS to the substrate queue (= FIFO order).
First arg consumed first by `emacs-command-loop-read-event'."
  (setq emacs-command-loop--unread-events
        (append emacs-command-loop--unread-events events))
  events)

(defvar emacs-command-loop--unread-switch-frame nil
  "A frame switch put off until the key sequence it interrupted was read.")

(defun emacs-command-loop-pending-p ()
  "Return non-nil when there is at least one event to read.
Includes processed input-method events, the substrate queue, a bound
`unread-command-events' and the running keyboard macro."
  (or (emacs-command-loop--requeued-p)
      (emacs-command-loop--macro-pending-p)))

(defun emacs-command-loop--requeued-p ()
  "Return non-nil when queued input is waiting, ignoring keyboard macros.
This is what `input-pending-p' sees, as in GNU."
  (or (and (boundp 'unread-post-input-method-events)
           unread-post-input-method-events)
      emacs-command-loop--unread-events
      (and (boundp 'unread-command-events)
           (symbol-value 'unread-command-events))
      emacs-command-loop--unread-switch-frame))

;;;; --- readers --------------------------------------------------------

(defvar executing-kbd-macro)
(defvar executing-kbd-macro-index)

(defun emacs-command-loop--macro-pending-p ()
  "Return non-nil when the running keyboard macro has events left."
  (and (boundp 'executing-kbd-macro)
       (or (stringp executing-kbd-macro) (vectorp executing-kbd-macro))
       (< executing-kbd-macro-index (length executing-kbd-macro))))

(defun emacs-command-loop--macro-event ()
  "Consume and return the next event of the running keyboard macro.
As keyboard.c `read_char' does, take it at `executing-kbd-macro-index';
a character of a string macro with its 8th bit set is a meta character."
  (let ((event (aref executing-kbd-macro executing-kbd-macro-index)))
    (setq executing-kbd-macro-index (1+ executing-kbd-macro-index))
    (if (and (stringp executing-kbd-macro) (<= 128 event 255))
        (logior (logand event 127) (ash 1 27))
      event)))

(defvar emacs-command-loop--event-reread-p nil
  "Non-nil when the last event read came from `unread-command-events'.
Such an event is not added to the keys of the command again.")

(defun emacs-command-loop--pop-event ()
  "Pop one event from the active queue.  Processed input-method events
come first, then substrate and bound `unread-command-events', then a frame
switch that a key sequence put off.  Return the event, or signal
`emacs-command-loop-no-input' on empty."
  (cond
   ((and (boundp 'unread-post-input-method-events)
         unread-post-input-method-events)
    (setq emacs-command-loop--post-input-event-p t)
    (let ((event (car unread-post-input-method-events)))
      (setq unread-post-input-method-events (cdr unread-post-input-method-events))
      event))
   (emacs-command-loop--unread-events
    (let ((ev (car emacs-command-loop--unread-events)))
      (setq emacs-command-loop--unread-events
            (cdr emacs-command-loop--unread-events))
      ev))
   ((and (boundp 'unread-command-events)
         (symbol-value 'unread-command-events))
    (let* ((q (symbol-value 'unread-command-events))
           (ev (car q)))
      (set 'unread-command-events (cdr q))
      ;; keyboard.c read_char: (t . EVENT) is an event read for the first
      ;; time, (no-record . EVENT) one to keep out of the lossage, and
      ;; (EVENT . disabled) a menu's.
      (cond ((eq (car-safe ev) t) (setq ev (cdr ev)))
            (t (when (eq (car-safe ev) 'no-record) (setq ev (cdr ev)))
               (setq emacs-command-loop--event-reread-p
                     (not (and (boundp 'executing-kbd-macro) executing-kbd-macro)))))
      (if (and (eq (cdr-safe ev) 'disabled)
               (or (symbolp (car ev)) (integerp (car ev))))
          (car ev)
        ev)))
   ((emacs-command-loop--macro-pending-p)
    (emacs-command-loop--macro-event))
   (emacs-command-loop--unread-switch-frame
    (prog1 emacs-command-loop--unread-switch-frame
      (setq emacs-command-loop--unread-switch-frame nil)))
   (t (signal 'emacs-command-loop-no-input nil))))

(defvar emacs-command-loop-input-poll-function nil
  "Frontend callback taking TIMEOUT-MS and returning one Emacs event or nil.
Nil TIMEOUT-MS means nonblocking; a nonnegative integer is a maximum wait.
The shared wait calls it nonblocking between timer/process dispatches.  GUI
and TTY adapters keep ownership of transport and event decoding; callbacks
must not dispatch commands.  Events obtained here are queued exactly once.")

(defvar emacs-command-loop-input-pending-function nil
  "Optional non-consuming, zero-argument frontend input query.
When absent, the shared wait polls and queues an event for later reading.")

(defvar emacs-command-loop-input-file-descriptor nil
  "Optional frontend input fd for the shared OS wait (TTY stdin is 0).
The poll callback still decodes events.  Frontends without an fd are checked
at bounded intervals; the callback contract does not change.")

(defvar emacs-command-loop--original-sleep-function
  (and (fboundp 'sleep-for) (symbol-function 'sleep-for))
  "Raw delay captured before the standalone sleep shim is installed.")

(defun emacs-command-loop--delay (seconds)
  "Delay without recursing through the shared wait.  Host Emacs stays native.
The raw OS sleep is preferred: the saved `sleep-for' providers measure
their deadline with `float-time', which a caller may have redefined."
  (if (eq (indirect-function 'sleep-for)
          (symbol-function 'emacs-command-loop-sleep-for))
      (if (fboundp 'emacs-cc-census-display-w302--sleep)
          (emacs-cc-census-display-w302--sleep seconds)
        (funcall emacs-command-loop--original-sleep-function seconds))
    (sleep-for seconds)))

(defun emacs-command-loop--observe-input (read)
  "Return pending-input state; READ allows polling into the shared queue."
  (or (emacs-command-loop--requeued-p)
      (and (boundp 'unread-input-method-events) unread-input-method-events)
      (and (not read) emacs-command-loop-input-pending-function
           (funcall emacs-command-loop-input-pending-function))
      (and emacs-command-loop-input-poll-function
           (or read (null emacs-command-loop-input-pending-function))
           (let ((event (funcall emacs-command-loop-input-poll-function nil)))
             (when event
               (emacs-command-loop-feed-events event)
               t)))))

(defun emacs-command-loop--now ()
  "Seconds on a clock that Lisp redefinitions of the time functions do not move.
GNU waits on its own C clock, so `sleep-for' ends even while a caller has
`current-time' or `float-time' redefined."
  (if (fboundp 'nelisp--monotonic-ns)
      (/ (nelisp--monotonic-ns) 1000000000.0)
    (float-time)))

(defvar emacs-command-loop-special-events nil
  "Special events the system delivered, oldest first, not yet handled.
keyboard.c keeps them in the input queue; here they are apart, so that a
query for input does not report them.")

(defun emacs-command-loop-run-special-events ()
  "Hand each queued special event to its `special-event-map' binding.
Return non-nil when one was handled."
  (let ((handled nil))
    (while emacs-command-loop-special-events
      (let* ((event (car emacs-command-loop-special-events))
             (binding (and (keymapp special-event-map)
                           (lookup-key special-event-map (vector (car event))))))
        (setq emacs-command-loop-special-events
              (cdr emacs-command-loop-special-events))
        (when (commandp binding)
          (setq handled t)
          (let ((last-input-event event)
                (spec (interactive-form binding)))
            ;; An "e" command receives the event that invoked it.
            (if (equal spec '(interactive "e"))
                (funcall binding event)
              (command-execute binding nil (vector event) t))))))
    handled))

(defun emacs-command-loop-wait (seconds input-mode &optional process just-this-one no-timers)
  "Service input, timers and processes through one deadline-based wait.
SECONDS is a timeout, or nil for an indefinite key wait.  INPUT-MODE is
`read' (queue decoded input and return), `peek' (return without consuming),
`sleep' (ignore input and wait the full timeout), or `process' (return on
selected process activity).  Return (INPUT-PENDING . PROCESS-ACTIVITY).
PROCESS selects the activity that ends a process wait; other processes are
still serviced unless JUST-THIS-ONE is non-nil.  Callback-only input
frontends without an fd are checked at most 10 milliseconds apart.
Ready fds wake immediately."
  ;; The former sleep provider reconciled cached terminal geometry before a
  ;; positive wait.  Keep that state transition even when poll handles the
  ;; delay, while zero-time input queries leave the cached geometry alone.
  (when (and (or (null seconds) (> seconds 0))
             (fboundp 'emacs-frame-builtins-reconcile-terminal-sizes))
    (emacs-frame-builtins-reconcile-terminal-sizes))
  (let* ((deadline (and seconds (+ (emacs-command-loop--now) (max 0 seconds))))
         (emacs-command-loop--waiting-for-input (memq input-mode '(read peek)))
         (done nil) (pending nil) (activity nil))
    (while (not done)
      (when (and (boundp 'emacs-process--adaptive-skip-current)
                 emacs-process--adaptive-skip-current
                 (fboundp 'emacs-process-adaptive-clear-current))
        (emacs-process-adaptive-clear-current))
      ;; Other threads run while this one waits, as in GNU's thread_select.
      (when (bound-and-true-p emacs-cc-thread-1--runnable) (thread-yield))
      (when (fboundp 'emacs-process-dispatch-pending)
        (when (emacs-process-dispatch-pending process just-this-one
                                              (null process))
          (setq activity t)))
      (when (and (null process)
                 (boundp 'emacs-process--adaptive-skip-pending)
                 emacs-process--adaptive-skip-pending
                 (fboundp 'emacs-process-adaptive-arm-general-wait))
        (emacs-process-adaptive-arm-general-wait))
      (when (fboundp 'emacs-cc-inotify-1-drain)
        (emacs-cc-inotify-1-drain))
      (when (eq input-mode 'read)
        (emacs-command-loop-run-special-events))
      (when (memq input-mode '(read peek))
        (setq pending (emacs-command-loop--observe-input (eq input-mode 'read))))
      (when (and (not no-timers) (fboundp 'emacs-timer-run-pending))
        (emacs-timer-run-pending))
      ;; A batch session never becomes idle (keyboard.c starts idleness
      ;; only when it reads from a terminal).
      (when (and (not no-timers) (not noninteractive)
                 (fboundp 'emacs-timer-idle-seconds))
        (when (and (not pending) (fboundp 'emacs-timer-run-idle))
          (emacs-timer-run-idle (emacs-timer-idle-seconds))))
      ;; Timer/filter callbacks may have queued input.
      (when (and (memq input-mode '(read peek)) (emacs-command-loop--requeued-p))
        (setq pending t))
      ;; A source query may reap a child that exited after the dispatch above.
      ;; Drain its final output and queued status before ending the wait.
      (when (and (eq input-mode 'process) (not activity)
                 (or process (null deadline))
                 (fboundp 'emacs-process-wait-source-p)
                 (not (emacs-process-wait-source-p process)))
        (when (and (fboundp 'emacs-process-dispatch-pending)
                   (emacs-process-dispatch-pending process just-this-one
                                                   (null process)))
          (setq activity t))
        (setq done t))
      (setq done (or done pending
                     (and (eq input-mode 'process) activity
                          (not (and (null process)
                                    (boundp 'emacs-process--adaptive-skip-current)
                                    emacs-process--adaptive-skip-current
                                    (fboundp 'emacs-process-adaptive-current-p)
                                    (emacs-process-adaptive-current-p))))
                     (and deadline (>= (emacs-command-loop--now) deadline))))
      (unless done
        (let* ((maximum (if deadline (max 0 (- deadline (emacs-command-loop--now))) 3600.0))
               (maximum (if (bound-and-true-p emacs-cc-thread-1--runnable)
                            (min maximum 0.001)
                          maximum))
               (timer-delay
                (and (not no-timers) (fboundp 'emacs-timer-next-delay)
                     (emacs-timer-next-delay maximum)))
               (process-source
                (or (and (fboundp 'emacs-process--native-live-processes)
                         (emacs-process--native-live-processes))
                    (and (boundp 'emacs-process-events--all)
                         emacs-process-events--all)
                    (and (fboundp 'nelisp-net-live-processes)
                         (nelisp-net-live-processes))))
               (callback-only-input
                (and (memq input-mode '(read peek))
                     (or emacs-command-loop-input-poll-function
                         emacs-command-loop-input-pending-function)
                     (not (integerp emacs-command-loop-input-file-descriptor))))
               (adaptive-delay
                (and (null process)
                     (boundp 'emacs-process--adaptive-skip-current)
                     emacs-process--adaptive-skip-current
                     (fboundp 'emacs-process-adaptive-wait-delay)
                     (emacs-process-adaptive-wait-delay)))
               (ceiling (cond (callback-only-input 0.01)
                              ;; A host without the fd wait polls the watches.
                              ((and (boundp 'emacs-cc-inotify-1-watches)
                                    emacs-cc-inotify-1-watches
                                    (not (string-prefix-p
                                          "x86_64" system-configuration)))
                               0.05)
                              (t maximum)))
               (slice (min maximum (or timer-delay maximum) ceiling
                           (or adaptive-delay maximum)))
               ;; If no OS wait could be performed, continue polling input
               ;; frontends at the legacy cadence, even when an fd was
               ;; configured but this runtime cannot poll it.
               (fallback-slice (if (or (memq input-mode '(read peek))
                                       process-source)
                                   (min slice 0.01)
                                 slice)))
          (if (and (fboundp 'emacs-process-wait-fds)
                   (emacs-process-wait-fds
                    slice (and (memq input-mode '(read peek))
                               emacs-command-loop-input-file-descriptor)
                    process just-this-one))
              nil
            (emacs-command-loop--delay fallback-slice)))))
    (when (and (boundp 'emacs-process--adaptive-skip-current)
               emacs-process--adaptive-skip-current
               (fboundp 'emacs-process-adaptive-clear-current))
      (emacs-process-adaptive-clear-current))
    (cons (and pending t) activity)))

(defun emacs-command-loop-input-pending-p (&optional check-timers)
  "Query input without consuming a key.  CHECK-TIMERS services due timers."
  (car (emacs-command-loop-wait 0 'peek nil nil (not check-timers))))

(defun emacs-command-loop-sit-for (seconds &optional nodisp)
  "Wait SECONDS with dispatch; return nil on input, t on timeout."
  (unless (numberp seconds)
    (signal 'wrong-type-argument (list 'numberp seconds)))
  (if (<= seconds 0)
      ;; GNU `sit-for': a non-positive wait only checks for input and
      ;; redisplays.  Run due ordinary timers as `input-pending-p' does, but
      ;; never idle timers: Emacs is not idle while a caller (for example a
      ;; fontification function inside redisplay) polls with (sit-for 0 t).
      (progn
        (when (fboundp 'emacs-timer-run-pending) (emacs-timer-run-pending))
        (if (car (emacs-command-loop-wait 0 'peek nil nil t))
            nil
          (unless nodisp (when (fboundp 'redisplay) (redisplay)))
          t))
    (unless nodisp (when (fboundp 'redisplay) (redisplay)))
    (not (car (emacs-command-loop-wait seconds 'peek)))))

(defun emacs-command-loop-sleep-for (seconds &optional millisec)
  "Wait the full duration, dispatching timers/processes and preserving input."
  (unless (numberp seconds)
    (signal 'wrong-type-argument (list 'numberp seconds)))
  (unless (or (null millisec) (integerp millisec))
    (signal 'wrong-type-argument (list 'integerp millisec)))
  (emacs-command-loop-wait (+ seconds (/ (or millisec 0) 1000.0)) 'sleep)
  nil)

(defvar emacs-command-loop--post-input-event-p nil)
(defvar unread-post-input-method-events nil)
(defvar input-method-function #'list)

(defun emacs-command-loop--read-event-raw (&optional prompt _suppress seconds)
  "Read one event: from the queue, else via
`emacs-command-loop-input-poll-function' (e.g. live TUI stdin) when the queue is
empty.  PROMPT is ignored; SECONDS, when non-nil, is the maximum wait passed to
the poll function (converted to milliseconds).

Side effect: updates `emacs-command-loop--last-input-event' (and the
non-menu mirror)."
  (ignore prompt)
  (setq emacs-command-loop--post-input-event-p nil
        emacs-command-loop--event-reread-p nil)
  (when (and emacs-command-loop--quit-flag
             (not emacs-command-loop--inhibit-quit))
    (setq emacs-command-loop--quit-flag nil)
    (signal 'emacs-command-loop-quit nil))
  (unless (emacs-command-loop-pending-p)
    (cond (emacs-command-loop-input-poll-function
           (emacs-command-loop-wait seconds 'read))
          ;; Without an input source, a timed read still waits, running
          ;; timers, processes and the special events that arrive.
          ((or seconds
               emacs-command-loop-special-events
               (and (boundp 'emacs-cc-inotify-1-watches)
                    emacs-cc-inotify-1-watches))
           (emacs-command-loop-wait (or seconds 0) 'read))))
  (let* ((reread (or (and (boundp 'unread-post-input-method-events)
                          unread-post-input-method-events)
                     (and (null emacs-command-loop--unread-events)
                          (boundp 'unread-command-events)
                          (symbol-value 'unread-command-events))))
         (ev (if (emacs-command-loop-pending-p)
                 (emacs-command-loop--pop-event)
               ;; Internal readers use this condition to finish timed reads
               ;; or signal EOF.  Public bridges translate timeouts to nil.
               (signal 'emacs-command-loop-no-input nil))))
    (when (and ev (fboundp 'emacs-timer-reset-idle)) (emacs-timer-reset-idle))
    ;; Input that no keyboard macro replays counts towards auto-saving.
    ;; Like keyboard.c, an event given back through `unread-command-events'
    ;; or returned by the input method was counted when it first arrived.
    (when (and (boundp 'num-nonmacro-input-events)
               (not reread)
               (not (bound-and-true-p executing-kbd-macro)))
      (setq num-nonmacro-input-events (1+ num-nonmacro-input-events)))
    ;; keyboard.c read_char records the last input event only; the last
    ;; non-menu event is a command-level fact (`emacs-command-loop-note-command-event').
    (when (memq ev '(menu-bar tool-bar))
      (setq emacs-command-loop--in-menu-sequence t))
    (setq emacs-command-loop--last-input-event ev)
    ;; Track X follow-up (2026-05-05): also publish the event to the
    ;; canonical unprefixed defvars (= what `self-insert-command' /
    ;; `digit-argument' / etc. read).  Without this mirror the public
    ;; `last-input-event' / `last-nonmenu-event' stay nil, and any
    ;; command dispatched via `emacs-command-loop-step' that consults
    ;; them sees a stale nil even though the prefixed slot was set.
    (when (boundp 'last-input-event)
      (set 'last-input-event ev))
    ev))

(defun emacs-command-loop-read-event (&optional prompt inherit-input-method seconds)
  "Read an event, optionally inheriting the current input method.
Processed input-method events take priority and are not transformed again."
  (let ((done nil) event)
    (while (not done)
      (setq event (emacs-command-loop--read-event-raw prompt nil seconds))
      (if (and inherit-input-method
               (not emacs-command-loop--post-input-event-p)
               (integerp event) (>= event 32) (< event 256) (/= event 127)
               (boundp 'input-method-function) input-method-function)
          (setq unread-post-input-method-events
                (append (funcall input-method-function event)
                        unread-post-input-method-events))
        (setq done t)))
    ;; The raw reader already kept `last-nonmenu-event' off menu and focus
    ;; events; publish its value rather than this event.
    (setq emacs-command-loop--last-input-event event)
    (when (boundp 'last-input-event) (setq last-input-event event))
    event))

(defun emacs-command-loop-note-command-event (event)
  "Record EVENT, the event that invoked a command, as `last-nonmenu-event'.
keyboard.c read_key_sequence: a menu-bar/tool-bar sequence keeps the event
that preceded it (the mouse invocation); focus events never count.  The
menu state ends with the command."
  (cond
   (emacs-command-loop--in-menu-sequence
    (setq emacs-command-loop--in-menu-sequence nil))
   ((memq event '(focus-in focus-out)) nil)
   (t (setq emacs-command-loop--last-nonmenu-event event)
      (when (boundp 'last-nonmenu-event) (set 'last-nonmenu-event event)))))

(defun emacs-command-loop--ascii-event (event)
  "Convert symbolic EVENT to its ASCII equivalent when it has one."
  (if (not (symbolp event)) event
    (let* ((mask (get event 'event-symbol-element-mask))
           (base (if mask (car mask) event))
           (character (or (get base 'ascii-character)
                          (cdr (assq base '((return . 13) (tab . 9)
                                           (linefeed . 10) (escape . 27)
                                           (space . 32) (backspace . 8)
                                           (delete . 127)))))))
      (if (fixnump character)
          (logior character (if (and mask (fixnump (cadr mask))) (cadr mask) 0))
        event))))

(defun emacs-command-loop-read-char (&optional prompt inherit-input-method seconds)
  "Like `read-event' but require the result to be a character (integer).
Any other event is an error and stays unread; nil means a timeout."
  (let ((ev (emacs-command-loop-read-event prompt inherit-input-method seconds)))
    (cond
     ((null ev) nil)
     ((integerp (setq ev (emacs-command-loop--ascii-event ev)))
      (char-resolve-modifiers ev))
     (t (setq unread-command-events (list ev))
        (error "Non-character input-event")))))

(defun emacs-command-loop-read-command (prompt &optional default-value)
  "Read a command name with completion, returning the symbol.
MVP: routes through the minibuffer reader (when available) and
falls back to a queue-fed string.  DEFAULT-VALUE is used when the
read input is empty."
  (unless (stringp prompt)
    (signal 'wrong-type-argument (list 'stringp prompt)))
  (let* ((reader (cond
                  ((fboundp 'emacs-minibuffer-completing-read)
                   (lambda (p)
                     (emacs-minibuffer-completing-read
                      p obarray 'commandp t nil
                      'extended-command-history default-value)))
                  ((fboundp 'completing-read)
                   (lambda (p)
                     (completing-read p obarray 'commandp t nil
                                      'extended-command-history
                                      default-value)))
                  (t (lambda (_p)
                       (let ((ev (emacs-command-loop--pop-event)))
                         (cond ((stringp ev) ev)
                               ((symbolp ev) (symbol-name ev))
                               (t (format "%s" ev))))))))
         (input (funcall reader prompt))
         (name (cond
                ((or (null input) (and (stringp input)
                                       (= (length input) 0)))
                 (cond ((symbolp default-value) default-value)
                       ((stringp default-value) (intern default-value))
                       (t nil)))
                ((symbolp input) input)
                ((stringp input) (intern input))
                (t (signal 'wrong-type-argument
                           (list 'string-or-symbol input))))))
    name))

;;;; --- this-command-keys family --------------------------------------

(defun emacs-command-loop-clear-this-command-keys (&optional keep-record)
  "Reset the per-command key accumulator.  KEEP-RECORD reserved for
parity; the substrate has no recent-keys ring yet."
  (ignore keep-record)
  (setq emacs-command-loop--this-command-keys ""
        emacs-command-loop--this-command-key-events []))

(defun emacs-command-loop-record-key (event)
  "Append EVENT to the current command-keys accumulator.
Integer events are appended as their character; other events are
appended as their `format'-printed representation (= MVP)."
  (let ((s (cond
            ((characterp event) (string event))
            ((stringp event)  event)
            ((symbolp event)  (symbol-name event))
            ;; A mouse event's position holds the window object, whose
            ;; printed form can be hundreds of KB; record only its head.
            ((and (consp event) (symbolp (car event)))
             (symbol-name (car event)))
            (t (format "%s" event)))))
    (setq emacs-command-loop--this-command-keys
          (concat emacs-command-loop--this-command-keys s))
    (setq emacs-command-loop--this-command-key-events
          (vconcat emacs-command-loop--this-command-key-events (vector event)))
    (setq emacs-command-loop--last-command-event event)
    ;; Track X follow-up (2026-05-05): mirror to the public unprefixed
    ;; `last-command-event' so `self-insert-command' (= reads it for the
    ;; char to insert) and other interactive commands see the value the
    ;; command-loop just consumed.  Same rationale as `read-event'.
    (when (boundp 'last-command-event)
      (set 'last-command-event event))
    s))

(defun emacs-command-loop-this-command-keys ()
  "Return the accumulated key string for the current command."
  (if (emacs-command-loop--keys-stringable-p emacs-command-loop--this-command-key-events)
      (emacs-command-loop--vec->string emacs-command-loop--this-command-key-events)
    (copy-sequence emacs-command-loop--this-command-key-events)))

(defun emacs-command-loop-this-command-keys-vector ()
  "Return the canonical invoking events, preserving modifier bits."
  (copy-sequence emacs-command-loop--this-command-key-events))

(defun emacs-command-loop-recent-keys (&optional _include-cmds)
  "Return recent command input as a vector.
The standalone substrate does not keep a lossage ring yet, so this returns
the current command key accumulator in the same vector shape."
  (emacs-command-loop-this-command-keys-vector))

;;;; --- command bookkeeping -------------------------------------------

(defun emacs-command-loop-set-this-command (cmd)
  "Set the command currently being dispatched to CMD."
  (setq emacs-command-loop--this-command      cmd
        emacs-command-loop--real-this-command cmd)
  (when (boundp 'this-command) (set 'this-command cmd))
  (when (boundp 'real-this-command) (set 'real-this-command cmd)))

(defun emacs-command-loop-mark-command-finished ()
  "Promote `this-command' → `last-command' and clear the key buffer.
Called by `command-loop-1' (B.4) at the end of each iteration."
  (let ((real-command (or (and (boundp 'real-this-command)
                               (symbol-value 'real-this-command))
                          emacs-command-loop--real-this-command)))
    (setq emacs-command-loop--last-command
          (if (boundp 'this-command) (symbol-value 'this-command)
            emacs-command-loop--this-command)
          emacs-command-loop--this-command nil
          emacs-command-loop--real-this-command nil)
    (when (boundp 'last-command)
      (set 'last-command emacs-command-loop--last-command))
    (when (boundp 'real-last-command)
      (set 'real-last-command real-command))
    (emacs-command-loop-clear-this-command-keys)))

;;;; --- read-key-sequence (Phase B.2) ---------------------------------

(defvar emacs-command-loop--last-read-position nil
  "Mouse position used for the most recently read key sequence.")

(defun emacs-command-loop--keys-stringable-p (vec)
  "Return non-nil when VEC can be represented as a GNU key string."
  (let ((i 0) (ok t))
    (while (and ok (< i (length vec)))
      (let ((e (aref vec i)))
        (unless (or (and (integerp e) (<= 0 e) (< e 128))
                    (and (integerp e) (<= #x8000000 e) (< e #x8000080)))
          (setq ok nil)))
      (setq i (1+ i)))
    ok))

(defun emacs-command-loop--vec->string (vec)
  "Return a key string, encoding ASCII meta events as unibyte high bytes."
  (let ((i 0) (meta nil) (chars nil))
    (while (< i (length vec))
      (let ((e (aref vec i)))
        (when (>= e #x8000000)
          (setq e (+ (- e #x8000000) 128) meta t))
        (push e chars))
      (setq i (1+ i)))
    (apply (if meta #'unibyte-string #'string) (nreverse chars))))

(defconst emacs-command-loop--read-key-elts 30
  "keyboard.c READ_KEY_ELTS: the most events in one key sequence.")

(defvar emacs-command-loop--sequence-command nil
  "Command chosen by the last key sequence read, when no keymap chose it.
It is `prefix-help-command' after a help character that ends an unbound
sequence, else nil.")

(defvar emacs-command-loop--raw-keys nil
  "Events of the last key sequence before translation, newest first.")

(defvar current-key-remap-sequence)
(defvar translate-upper-case-key-bindings)
(defvar this-command-keys-shift-translated)
(defvar prefix-help-command)
(defvar help-char)
(defvar help-event-list)
(defvar executing-kbd-macro)

(defun emacs-command-loop--ensure-translation-maps ()
  "Ensure the three key-translation keymaps exist as sparse keymaps (Doc 06 A3).
No-op for entries that already hold a keymap (= host C builtins)."
  (when (fboundp 'make-sparse-keymap)
    (dolist (sym '(input-decode-map function-key-map key-translation-map))
      (unless (and (boundp sym)
                   (fboundp 'keymapp)
                   (keymapp (symbol-value sym)))
        (set sym (make-sparse-keymap))))))

(defun emacs-command-loop--auto-save-delay (size timeout)
  "Return the idle seconds before auto-saving a buffer of SIZE characters.
keyboard.c stretches TIMEOUT logarithmically with the size."
  (let ((pages (1+ (ash size -8)))
        (level 0))
    (while (> pages 64)
      (setq level (1+ level)
            pages (- pages (ash pages -2))))
    (/ (* (max level 4) timeout) 4)))

(defun emacs-command-loop--auto-save-ready-p ()
  "Return non-nil in a live session that can auto-save."
  (and (not noninteractive)
       emacs-command-loop-input-poll-function
       (fboundp 'do-auto-save)
       (boundp 'emacs-cc-fileio-1-last-auto-save)))

(defun emacs-command-loop-auto-save-interval-check ()
  "Auto-save once `auto-save-interval' input events have arrived.
keyboard.c's read_char does this before it reads the next event."
  (when (emacs-command-loop--auto-save-ready-p)
    ;; startup.el names the session's list file; recover-session reads it.
    (unless (bound-and-true-p auto-save-list-file-name)
      (when (bound-and-true-p auto-save-list-file-prefix)
        (setq auto-save-list-file-name
              (expand-file-name
               (format "%s%d-%s~" auto-save-list-file-prefix
                       (emacs-pid) (system-name))))))
    (when (and (> auto-save-interval 0)
               (> (- num-nonmacro-input-events emacs-cc-fileio-1-last-auto-save)
                  (max auto-save-interval 20)))
      (do-auto-save auto-save-no-message))))

(defun emacs-command-loop--auto-save-idle-delay ()
  "Return the idle seconds after which an auto-save is due, or nil."
  (when (and (emacs-command-loop--auto-save-ready-p)
             (> num-nonmacro-input-events emacs-cc-fileio-1-last-auto-save)
             (integerp auto-save-timeout)
             (> auto-save-timeout 0))
    (emacs-command-loop--auto-save-delay (buffer-size) auto-save-timeout)))

(defun emacs-command-loop-auto-save-idle-check (idle)
  "Auto-save when IDLE seconds reach `auto-save-timeout'.
Return non-nil when it did."
  (let ((delay (emacs-command-loop--auto-save-idle-delay)))
    (when (and delay (>= idle delay))
      (do-auto-save auto-save-no-message)
      t)))

(defun emacs-command-loop--maybe-auto-save ()
  "Auto-save as keyboard.c's read_char does before the command loop reads."
  (unless (emacs-command-loop-pending-p)
    (emacs-command-loop-auto-save-interval-check)
    (let ((delay (emacs-command-loop--auto-save-idle-delay)))
      (when delay
        (unless (car (emacs-command-loop-wait delay 'peek))
          (do-auto-save auto-save-no-message))))))

(defun emacs-command-loop--keymapp (object)
  "Non-nil when OBJECT is a keymap or a symbol naming one."
  (and object
       (or (and (fboundp 'emacs-keymap-keymapp) (emacs-keymap-keymapp object))
           (and (fboundp 'keymapp) (keymapp object)))))

(defun emacs-command-loop--event-kind (event)
  "Return the `event-kind' of EVENT, a list whose head is a symbol.
The frontends make mouse events without the property GNU's keyboard.c
puts on every event symbol, so the name decides for those."
  (let ((head (car-safe event)))
    (and head (symbolp head)
         (or (get head 'event-kind)
             (cond ((memq head '(switch-frame select-window)) 'switch-frame)
                   ((string-match-p
                     "\\`\\(?:[CMSAHs]-\\)*\\(?:\\(?:double-\\|triple-\\)?\\(?:down-\\|drag-\\)?mouse-[0-9]\\|\\(?:double-\\|triple-\\)?wheel-\\)"
                     (symbol-name head))
                    'mouse-click))))))

(defun emacs-command-loop--lookup-binding (vec position)
  "Return the binding of VEC in the maps active at POSITION, or nil."
  (let ((binding (cond
                  ((fboundp 'emacs-keymap-key-binding)
                   (emacs-keymap-key-binding vec t nil position))
                  ((fboundp 'key-binding) (key-binding vec t nil position)))))
    (and (not (numberp binding)) binding)))

(defun emacs-command-loop--undefined-binding-p (binding)
  "keyboard.c test_undefined."
  (or (null binding) (eq binding 'undefined)
      (and (symbolp binding) (fboundp 'command-remapping)
           (eq (command-remapping binding) 'undefined))))

(defun emacs-command-loop--remap-start (symbol)
  "Return the scan state [PARENT MAP START END] for the keymap in SYMBOL."
  (let ((map (and (boundp symbol) (symbol-value symbol))))
    (vector map map 0 0)))

(defun emacs-command-loop--remap-rewind (state position)
  "Move the scan STATE back to POSITION unless it starts before it."
  (let ((start (min position (aref state 2))))
    (aset state 2 start) (aset state 3 start) (aset state 1 (aref state 0))))

(defun emacs-command-loop--remap-shift (state diff)
  "Move the scan STATE by DIFF events."
  (aset state 2 (+ (aref state 2) diff))
  (aset state 3 (+ (aref state 3) diff)))

(defun emacs-command-loop--remap-step (keybuf state input doit prompt)
  "keyboard.c keyremap_step: advance STATE over KEYBUF by one event.
INPUT is the number of events in KEYBUF.  When the events scanned so far
are translated and DOIT is non-nil, replace them and return the change in
length; else return nil.  PROMPT is for a translation function."
  (let* ((start (aref state 2)) (end (aref state 3))
         (key (aref keybuf end))
         (next (and (emacs-command-loop--keymapp (aref state 0))
                    (fboundp 'emacs-keymap-lookup-key)
                    (emacs-keymap-lookup-key
                     (emacs-command-loop--resolve-keymap (aref state 1))
                     (vector (if (consp key) (car key) key)) t))))
    (aset state 3 (setq end (1+ end)))
    (when (numberp next) (setq next nil))
    ;; A symbol whose function definition is a keymap or an array.
    (when (and next (symbolp next) (fboundp next)
               (let ((function (indirect-function next)))
                 (or (arrayp function) (emacs-command-loop--keymapp function))))
      (setq next (indirect-function next)))
    (when (and doit next (functionp next))
      (let ((function next)
            (current-key-remap-sequence (substring keybuf start end)))
        (setq next (funcall function prompt))
        (unless (or (null next) (vectorp next) (stringp next))
          (signal 'error (list "Function returns invalid key sequence" function)))))
    (if (and doit (or (vectorp next) (stringp next)))
        (let* ((len (length next)) (diff (- len (- end start))) (i 0))
          (when (<= (- emacs-command-loop--read-key-elts input) diff)
            (error "Key sequence too long"))
          (cond ((< diff 0)
                 (setq i end)
                 (while (< i input)
                   (aset keybuf (+ i diff) (aref keybuf i))
                   (setq i (1+ i))))
                ((> diff 0)
                 (setq i (1- input))
                 (while (>= i end)
                   (aset keybuf (+ i diff) (aref keybuf i))
                   (setq i (1- i)))))
          (setq i 0)
          (while (< i len)
            (aset keybuf (+ start i) (aref next i))
            (setq i (1+ i)))
          (setq end (+ end diff))
          (aset state 2 end) (aset state 3 end) (aset state 1 (aref state 0))
          diff)
      (if (emacs-command-loop--keymapp next)
          (aset state 1 next)
        ;; No bound suffix: try a new start.
        (aset state 2 (setq start (1+ start)))
        (aset state 3 start)
        (aset state 1 (aref state 0)))
      nil)))

(defun emacs-command-loop--resolve-keymap (map)
  "Return the keymap that MAP is or names."
  (if (and (symbolp map) (fboundp 'indirect-function)) (indirect-function map) map))

(defun emacs-command-loop--reduce-mouse-event (key prefix position)
  "Find a simpler bound event for the unbound event KEY.
Drags reduce to clicks, multiple clicks to fewer; an up or down event has
nothing left and gives `drop'.  Else return (BINDING . EVENT) for the first
event bound after the events PREFIX in the maps at POSITION, or nil."
  (let* ((head (if (consp key) (car key) key))
         (elements (and head (symbolp head)
                        (internal-event-symbol-parse-modifiers head)))
         (base (car elements))
         (modifiers (copy-sequence (cdr elements)))
         (result nil))
    (while (and (null result)
                (or (memq 'up modifiers) (memq 'down modifiers) (memq 'drag modifiers)
                    (memq 'double modifiers) (memq 'triple modifiers)))
      (cond ((memq 'triple modifiers)
             (setq modifiers (cons 'double (delq 'triple modifiers))))
            ((memq 'double modifiers) (setq modifiers (delq 'double modifiers)))
            ((memq 'drag modifiers) (setq modifiers (delq 'drag modifiers)))
            (t (setq result 'drop)))
      (unless result
        (let* ((click (list (event-convert-list
                             (append (remq 'click modifiers) (list base)))
                            (car-safe (cdr-safe key))))
               (binding (emacs-command-loop--lookup-binding
                         (vconcat prefix (vector click)) position)))
          (when binding (setq result (cons binding click))))))
    result))

(defun emacs-command-loop--unshifted-key (key)
  "Return KEY without its shift, or nil when it has none.
An upper-case character gives the lower-case one."
  (cond
   ((integerp key)
    (let ((char (logand key #x3fffff)))
      (cond ((/= 0 (logand key #x2000000)) (logand key (lognot #x2000000)))
            ((and (characterp char) (/= (downcase char) char))
             (logior (downcase char) (logand key (lognot #x3fffff)))))))
   ((and key (symbolp key))
    (let ((elements (internal-event-symbol-parse-modifiers key)))
      (when (memq 'shift (cdr elements))
        (event-convert-list
         (append (remq 'click (remq 'shift (cdr elements)))
                 (list (car elements)))))))))

(defun emacs-command-loop--requeued-events-p ()
  "Non-nil when an unread event list holds an event."
  (or emacs-command-loop--unread-events
      (and (boundp 'unread-command-events) unread-command-events)
      (and (boundp 'unread-post-input-method-events) unread-post-input-method-events)
      (and (boundp 'unread-input-method-events) unread-input-method-events)))

(defun emacs-command-loop--read-keys-vec
    (prompt &optional dont-downcase-last can-return-switch-frame)
  "Read one key sequence as GNU read_key_sequence does; return a vector.
The sequence goes on while it is a prefix in the active keymaps or while its
end can still become a translation.  `input-decode-map' translates any
suffix, `local-function-key-map' (by default `function-key-map') a suffix of
an undefined sequence, and `key-translation-map' any suffix of the result.
An undefined key that is upper case or shifted is tried without the shift;
DONT-DOWNCASE-LAST keeps the original as the last key.  An unbound drag or
multiple click becomes the bound simpler click, and an unbound button-down
event is dropped.  A frame switch is put off unless it comes first and
CAN-RETURN-SWITCH-FRAME is non-nil.  PROMPT is for translation functions."
  (let* ((elts emacs-command-loop--read-key-elts)
         (keybuf (make-vector elts nil))
         (count 0)                      ; events in the sequence
         (mock 0)                       ; events of KEYBUF still to be reread
         (binding nil)
         (position nil)
         (first-unbound (1+ elts))
         (indec nil) (fkey nil) (keytran nil)
         (start-keys emacs-command-loop--this-command-keys)
         (start-events emacs-command-loop--this-command-key-events)
         (upcase (if (boundp 'translate-upper-case-key-bindings)
                     translate-upper-case-key-bindings
                   t))
         (shift-translated nil)
         (original nil) (original-position -1)
         (delayed-switch-frame nil)
         (first-event nil)
         (prefixed nil)                 ; events given a fake prefix key
         (phase 'entire))
    (setq emacs-command-loop--last-read-position nil
          emacs-command-loop--sequence-command nil
          emacs-command-loop--raw-keys nil)
    (when emacs-command-loop--dispatching-p
      (emacs-command-loop--maybe-auto-save))
    (while (not (eq phase 'done))
      (when (eq phase 'entire)
        (setq indec (emacs-command-loop--remap-start 'input-decode-map)
              fkey (emacs-command-loop--remap-start
                    (if (and (boundp 'local-function-key-map) local-function-key-map)
                        'local-function-key-map
                      'function-key-map))
              keytran (emacs-command-loop--remap-start 'key-translation-map)
              phase 'replay))
      (when (eq phase 'replay)
        (setq first-unbound (1+ elts)
              first-event (and (> mock 0) (aref keybuf 0))
              position (emacs-command-loop--sequence-position
                        first-event (and (> mock 1) (aref keybuf 1)))
              binding '(keymap)
              count 0
              emacs-command-loop--this-command-keys start-keys
              emacs-command-loop--this-command-key-events start-events
              phase 'read))
      (cond
       ;; Neither a prefix nor the start of a translation: the end.
       ((not (if binding
                 (emacs-command-loop--keymapp binding)
               (< (aref keytran 2) count)))
        (setq phase 'done))
       ;; The events up to FIRST-UNBOUND are neither bound nor part of a
       ;; translation: drop them.
       ((< first-unbound (aref keytran 2))
        (let ((drop (1+ first-unbound)) (i 0))
          (setq mock (- count drop))
          (while (< i mock)
            (aset keybuf i (aref keybuf (+ i drop)))
            (setq i (1+ i)))
          (dolist (state (list indec fkey keytran))
            (let ((start (- (aref state 2) drop)))
              (aset state 2 start) (aset state 3 start)
              (aset state 1 (aref state 0)))))
        (setq phase 'replay))
       ((>= count elts) (error "Key sequence too long"))
       ;; The end of a keyboard macro ends the command loop too.
       ((and (>= count mock)
             (boundp 'executing-kbd-macro) executing-kbd-macro
             (not (emacs-command-loop--requeued-events-p))
             (not (emacs-command-loop--macro-pending-p)))
        (setq count 0 mock 0 binding nil phase 'done))
       (t
        (let ((local-keys emacs-command-loop--this-command-keys)
              (local-events emacs-command-loop--this-command-key-events)
              (real-start count)
              (key (if (< count mock)
                       (aref keybuf count)
                     (emacs-command-loop-read-event prompt)))
              (new-binding nil)
              (kind nil))
          ;; NEXT is what to do instead of storing KEY: `key' reads another
          ;; event for this place, `replay' starts again with KEYBUF.
          (let ((next nil))
            (setq kind (and (consp key) (emacs-command-loop--event-kind key)))
            (cond
             ((and (>= count mock) (eq kind 'switch-frame)
                   (or (> count 0) (not can-return-switch-frame)))
              (setq delayed-switch-frame key next 'key))
             (t
              (when (>= count mock)
                (unless first-event
                  (setq first-event key
                        position (emacs-command-loop--sequence-position key nil)))
                (push (if (consp key) (copy-sequence key) key)
                      emacs-command-loop--raw-keys))
              (when (memq kind '(mouse-click touchscreen))
                (let ((area (car-safe (cdr-safe (car-safe (cdr key))))))
                  (when (or (consp area) (memq key prefixed))
                    (when (> count 0) (setq real-start (1- count))))
                  ;; A click outside the text area gets the area as a
                  ;; prefix key.
                  (when (and area (symbolp area) (not (memq key prefixed)))
                    (when (<= (- elts count) 1) (error "Key sequence too long"))
                    (aset keybuf count area)
                    (aset keybuf (1+ count) key)
                    (setq mock (+ count 2)
                          next 'key)
                    (push key prefixed)
                    (when (= count 0)
                      (setq position (car-safe (cdr key)))))))))
            (unless next
              ;; An event that was read before is recorded once.
              (when (or (< count mock)
                        (not emacs-command-loop--event-reread-p)
                        (equal emacs-command-loop--this-command-key-events []))
                (emacs-command-loop-record-key key))
              (setq new-binding
                    (emacs-command-loop--lookup-binding
                     (let ((prefix (substring keybuf 0 (1+ count))))
                       (aset prefix count key)
                       prefix)
                     position))
              (if new-binding
                  (setq first-unbound (max (1+ count) first-unbound))
                (setq first-unbound (min count first-unbound))
                (let ((simpler (emacs-command-loop--reduce-mouse-event
                                key (substring keybuf 0 count) position)))
                  (cond
                   ((eq simpler 'drop)
                    (when (> (aref indec 3) real-start)
                      (emacs-command-loop--remap-rewind indec real-start)
                      (when (> (aref fkey 3) real-start)
                        (emacs-command-loop--remap-rewind fkey real-start)
                        (when (> (aref keytran 3) real-start)
                          (emacs-command-loop--remap-rewind keytran real-start))))
                    (if (= count real-start)
                        (setq mock 0 next 'key)
                      (setq mock real-start next 'replay)))
                   (simpler
                    (setq new-binding (car simpler) key (cdr simpler)))))))
            (cond
             ((eq next 'replay) (setq phase 'replay))
             (next
              (when (and (= count 0) (= mock 0)) (setq first-event nil))
              (setq emacs-command-loop--this-command-keys local-keys
                    emacs-command-loop--this-command-key-events local-events))
             (t
              (setq binding new-binding)
              (aset keybuf count key)
              (setq count (1+ count))
              (setq phase
                    (emacs-command-loop--scan-translations
                     keybuf count mock binding indec fkey keytran prompt))
              (cond
               ((integerp phase) (setq mock phase phase 'replay))
               ((or binding (< (aref keytran 2) count)))
               ;; Undefined and not part of a translation: try the key
               ;; without its shift.
               ((let ((new-key (and upcase (integerp key)
                                    (emacs-command-loop--unshifted-key key))))
                  (when new-key
                    (setq original key original-position (1- count)
                          mock (max count mock) shift-translated t phase 'replay)
                    (aset keybuf (1- count) new-key)
                    t)))
               ((and (> count 1)
                     (let ((head (if (consp key) (car key) key)))
                       (or (and (boundp 'help-char) (eql head help-char))
                           (and (boundp 'help-event-list)
                                (memql head help-event-list)))))
                (setq emacs-command-loop--sequence-command
                      (and (boundp 'prefix-help-command) prefix-help-command)
                      phase 'done))
               ((let ((new-key (and upcase (emacs-command-loop--unshifted-key key))))
                  (when new-key
                    (setq original key original-position (1- count)
                          mock (max count mock) shift-translated t phase 'replay)
                    (aset keybuf (1- count) new-key)
                    ;; `function-key-map' applies to the result, so that
                    ;; S-backspace becomes DEL by way of backspace.
                    (aset fkey 2 0) (aset fkey 3 0)
                    (aset keytran 2 0) (aset keytran 3 0)
                    t)))))))))))
    (setq emacs-command-loop--unread-switch-frame
          (or delayed-switch-frame emacs-command-loop--unread-switch-frame)
          emacs-command-loop--last-read-position position)
    (when (and (or dont-downcase-last (null binding))
               (> count 0) (= (1- count) original-position))
      (aset keybuf (1- count) original)
      (setq shift-translated nil))
    (when shift-translated (setq this-command-keys-shift-translated t))
    ;; Events made by a translation or a prefix are returned together.
    (while (< count mock)
      (emacs-command-loop-record-key (aref keybuf count))
      (setq count (1+ count)))
    (substring keybuf 0 count)))

(defun emacs-command-loop--sequence-position (first second)
  "Return the mouse position of a sequence that starts with FIRST and SECOND.
The position of a click is in SECOND when FIRST is its fake prefix key."
  (cond ((consp first) (car-safe (cdr first)))
        ((and first (consp second)
              (eq first (car-safe (cdr-safe (car-safe (cdr second))))))
         (car-safe (cdr second)))))

(defun emacs-command-loop--scan-translations
    (keybuf count mock binding indec fkey keytran prompt)
  "Scan the COUNT events of KEYBUF in the three translation maps.
INDEC, FKEY and KEYTRAN are their scan states.  Return the new number of
events to reread when one of them translated something, else `read'.
MOCK, BINDING and PROMPT are as in `emacs-command-loop--read-keys-vec'."
  (let ((input (max count mock)) (diff nil))
    (while (and (null diff) (< (aref indec 3) count))
      (setq diff (emacs-command-loop--remap-step keybuf indec input t prompt)))
    (unless diff
      (if (and (>= (aref indec 2) count)
               (not (emacs-command-loop--keymapp binding))
               (not (emacs-command-loop--undefined-binding-p binding)))
          ;; A complete binding: there is no function key in here.
          (when (< (aref fkey 2) count)
            (aset fkey 2 count) (aset fkey 3 count) (aset fkey 1 (aref fkey 0)))
        (while (and (null diff) (< (aref fkey 3) (aref indec 2)))
          (setq diff (emacs-command-loop--remap-step
                      keybuf fkey input
                      (and (= (1+ (aref fkey 3)) count)
                           (emacs-command-loop--undefined-binding-p binding))
                      prompt))
          (when diff (emacs-command-loop--remap-shift indec diff)))))
    (while (and (null diff) (< (aref keytran 3) (aref fkey 2)))
      (setq diff (emacs-command-loop--remap-step keybuf keytran input t prompt))
      (when diff
        (emacs-command-loop--remap-shift indec diff)
        (emacs-command-loop--remap-shift fkey diff)))
    (if diff (+ input diff) 'read)))

(defun emacs-command-loop-read-key-sequence (&optional prompt continue
                                                       dont-downcase
                                                       can-return-switch
                                                       _cmd-loop)
  "Read one complete key sequence; return a string or a vector.
Returns a string when every event in the sequence is an unmodified
ASCII char, else a vector.  Unless CONTINUE is non-nil the sequence
starts a fresh `this-command-keys', as GNU's read_key_sequence does;
`read-key' relies on that to detect its first key.  DONT-DOWNCASE and
CAN-RETURN-SWITCH are as in `read-key-sequence'."
  (let ((vec (emacs-command-loop-read-key-sequence-vector
              prompt continue dont-downcase can-return-switch)))
    (if (emacs-command-loop--keys-stringable-p vec)
        (emacs-command-loop--vec->string vec)
      vec)))

(defun emacs-command-loop-read-key-sequence-vector (&optional prompt
                                                              continue
                                                              dont-downcase
                                                              can-return-switch
                                                              _cmd-loop)
  "Like `emacs-command-loop-read-key-sequence' but always vector."
  (unless continue (emacs-command-loop-clear-this-command-keys))
  (emacs-command-loop--read-keys-vec prompt dont-downcase can-return-switch))

;;;; --- prefix-arg state (Phase B.3 placeholder, B.5 driver) ----------

(defvar emacs-command-loop--prefix-arg nil
  "Pending prefix arg to be consumed by the next `call-interactively'.
Set by `universal-argument' / `digit-argument' (= B.5).")

(defvar emacs-command-loop--current-prefix-arg nil
  "The prefix arg in effect for the command currently being executed.
Bound by `call-interactively' from `prefix-arg' before it dispatches.")

(defun emacs-command-loop--set-prefix-arg (arg)
  "Publish ARG as both the substrate and GNU pending prefix state."
  (setq emacs-command-loop--prefix-arg arg)
  (when (boundp 'prefix-arg)
    (set 'prefix-arg arg))
  arg)

;;;; --- call-interactively (Phase B.3) --------------------------------

(defun emacs-command-loop--prefix-numeric-value (arg)
  "Replicate `prefix-numeric-value' for the supported prefix-arg shapes.
- nil → 1
- `-' → -1
- (N) (= a list with one int from `\\[universal-argument]') → N
- integer N → N
- everything else → 1"
  (cond
   ((null arg) 1)
   ((eq arg '-) -1)
   ((integerp arg) arg)
   ((consp arg)
    (let ((head (car arg)))
      (cond
       ((eq head '-) -1)
       ((integerp head) head)
       (t 1))))
   (t 1)))

;;;; --- callint.c: arguments of an interactive call --------------------

(defun emacs-command-loop--check-mark (region)
  "callint.c check_mark: signal unless the mark can be used.
REGION non-nil means that the region is wanted."
  (unless (eq (marker-buffer (mark-marker)) (current-buffer))
    (error (if region "The mark is not set now, so there is no region"
             "The mark is not set now")))
  (when (and transient-mark-mode (not mark-even-if-inactive) (not mark-active))
    (signal 'mark-inactive nil)))

(defun emacs-command-loop--quotify-arg (value)
  "callint.c quotify_arg: a form that evaluates to VALUE."
  (if (or (consp value) (and value (symbolp value) (not (eq value t))))
      (list 'quote value)
    value))

(defun emacs-command-loop--record-command (function values)
  "Add the call of FUNCTION with the forms VALUES to `command-history'."
  (add-to-history 'command-history (cons function values) nil t))

(defun emacs-command-loop--fix-command (function values)
  "callint.c fix_command: modify the forms VALUES for the history.
The `interactive-args' property of FUNCTION names replacements, and nil
values of trailing optional arguments are dropped."
  (when (and (consp values) (symbolp function))
    (let ((reps (get function 'interactive-args)) (i 0) (arity (func-arity function)))
      (when (consp reps)
        (let ((tail values))
          (while tail
            (let ((rep (assq i reps)))
              (when rep (setcar tail (cdr rep))))
            (setq tail (cdr tail) i (1+ i)))))
      (when (and (integerp (car arity)) (integerp (cdr arity)))
        (let ((tail values) (final nil) (final-i 0) (i 0))
          (while (consp tail)
            (when (car tail) (setq final tail final-i i))
            (setq tail (cdr tail) i (1+ i)))
          (when (and (> final-i 0) (>= final-i (1- (car arity))))
            (setcdr final nil)))))))

(defun emacs-command-loop--event-with-parameters (keys index)
  "Index of the first event with parameters in KEYS from INDEX on."
  (while (and (< index (length keys)) (not (consp (aref keys index))))
    (setq index (1+ index)))
  index)

(defun emacs-command-loop--discarded-up-event (keys)
  "Read and return the up event when KEYS ends with a down event."
  (let ((event (aref keys (1- (length keys)))))
    (when (consp event) (setq event (car event)))
    (when (and (symbolp event)
               (memq 'down (cdr (get event 'event-symbol-elements))))
      (read-event))))

(defun emacs-command-loop--interactive-arguments (function string prefix keys record)
  "Read the arguments of FUNCTION as its interactive STRING says.
PREFIX is the raw prefix argument, KEYS the vector of the invoking
events, RECORD non-nil when the call goes into `command-history' in any
case.  Return a vector [ARGS FORMS FROM-TTY READ-ONLY]: the arguments,
the forms that stand for them in the history, whether one was read from
the terminal, and whether the command has to fail in a read-only buffer
after it was recorded."
  (let* ((pos 0) (end (length string)) (count (length keys))
         (next (if inhibit-mouse-event-check 0
                 (emacs-command-loop--event-with-parameters keys 0)))
         (args nil) (forms nil) (shown nil) (tty nil) (read-only nil)
         (up-event nil) (loop t))
    (while loop
      (let ((char (and (< pos end) (aref string pos))))
        (cond
         ((eq char ?+)
          (error "`+' is not used in `interactive' for ordinary commands"))
         ((eq char ?*)
          (when buffer-read-only
            (if (not record) (barf-if-buffer-read-only)
              (let ((i (1+ pos)))
                (while (< i end)
                  (unless (memq (aref string i) '(?r ?R ?p ?P ?\n))
                    (barf-if-buffer-read-only))
                  (setq i (1+ i))))
              (setq read-only t))))
         ((eq char ?-))
         ((eq char ?@)
          (let* ((event (and (< next count) (aref keys next)))
                 (window (car-safe (car-safe (cdr-safe event)))))
            (when (windowp window)
              (when (and (window-minibuffer-p window)
                         (not (and (> (minibuffer-depth) 0)
                                   (eq window (minibuffer-window)))))
                (error "Attempt to select inactive minibuffer window"))
              (run-hooks 'mouse-leave-buffer-hook)
              (select-window window))))
         ((eq char ?^) (handle-shift-selection))
         (t (setq loop nil)))
        (when loop (setq pos (1+ pos)))))
    (while (< pos end)
      (let* ((code (aref string pos))
             (eol (let ((i (1+ pos)))
                    (while (and (< i end) (not (eq (aref string i) ?\n)))
                      (setq i (1+ i)))
                    i))
             (prompt (apply #'format-message (substring string (1+ pos) eol)
                            (reverse shown)))
             (value nil) (show nil)
             ;; t: read from the terminal; nil: not worth a history entry;
             ;; a list: the form that computes the value.
             (varies t))
        (cond
         ((eq code ?a)
          (setq show (completing-read prompt obarray 'fboundp t nil nil nil nil)
                value (intern show)))
         ((eq code ?b)
          (setq value (current-buffer))
          (when (eq (selected-window) (minibuffer-window))
            (setq value (other-buffer value)))
          (setq value (read-buffer prompt value t)))
         ((eq code ?B)
          (setq value (read-buffer prompt (other-buffer (current-buffer)) nil)))
         ((eq code ?c)
          (setq value (read-char (propertize prompt 'face 'minibuffer-prompt)))
          (unless (characterp value) (error "Non-character input-event"))
          (setq show (char-to-string value)))
         ((eq code ?C)
          (setq show (completing-read prompt obarray 'commandp t nil nil nil nil)
                value (intern show)))
         ((eq code ?d)
          (setq value (point-marker) varies '(point)))
         ((eq code ?D)
          (setq value (read-file-name prompt nil default-directory 'lambda nil
                                      'file-directory-p)))
         ((eq code ?f) (setq value (read-file-name prompt nil nil 'lambda nil nil)))
         ((eq code ?F) (setq value (read-file-name prompt nil nil nil nil nil)))
         ((eq code ?G) (setq value (read-file-name prompt nil nil nil "" nil)))
         ((eq code ?i) (setq varies nil))
         ((memq code '(?k ?K))
          (let ((cursor-in-echo-area t)
                (prompt (propertize prompt 'face 'minibuffer-prompt)))
            (setq value (if (eq code ?k) (read-key-sequence prompt)
                          (read-key-sequence-vector prompt nil t))
                  show (key-description value)))
          (when (> (length value) 0)
            (setq up-event (or (emacs-command-loop--discarded-up-event value)
                               up-event))))
         ((eq code ?U)
          (when up-event
            (setq value (vector up-event) up-event nil
                  show (key-description value))))
         ((eq code ?e)
          (when (>= next count)
            (error "%s must be bound to an event with parameters"
                   (if (symbolp function) (symbol-name function) "command")))
          (setq value (aref keys next) varies nil next (1+ next))
          (unless inhibit-mouse-event-check
            (setq next (emacs-command-loop--event-with-parameters keys next))))
         ((eq code ?m)
          (emacs-command-loop--check-mark nil)
          (setq value (mark-marker) varies '(mark)))
         ((eq code ?M) (setq value (read-string prompt nil nil nil t)))
         ((or (eq code ?p) (and (eq code ?N) prefix))
          (setq value (prefix-numeric-value prefix) varies nil))
         ((memq code '(?n ?N))
          (setq value (read-number prompt) show (number-to-string value)))
         ((eq code ?P) (setq value prefix varies nil))
         ((and (eq code ?R) (not (use-region-p)))
          (setq args (cons nil args) shown (cons nil shown)
                forms (cons '(use-region-beginning) forms)
                varies '(use-region-end)))
         ((memq code '(?r ?R))
          (emacs-command-loop--check-mark t)
          (let* ((point (point-marker)) (mark (mark-marker))
                 (first (< point mark)))
            (setq args (cons (if first point mark) args) shown (cons nil shown)
                  forms (cons (if (eq code ?R) '(use-region-beginning)
                                '(region-beginning))
                              forms)
                  value (if (> point mark) point mark)
                  varies (if (eq code ?R) '(use-region-end) '(region-end)))))
         ((eq code ?s) (setq value (read-string prompt nil nil nil nil)))
         ((eq code ?S)
          (setq show (read-string prompt nil nil nil nil) value (intern show)))
         ((eq code ?v)
          (setq value (read-variable prompt) show (symbol-name value)))
         ((eq code ?x)
          (setq value (read-minibuffer prompt) show (prin1-to-string value)))
         ((eq code ?X)
          (setq value (eval-minibuffer prompt) show (prin1-to-string value)))
         ((eq code ?Z)
          (if (null prefix) (setq varies nil)
            (setq value (read-non-nil-coding-system prompt)
                  show (symbol-name value))))
         ((eq code ?z)
          (setq value (read-coding-system prompt) show (symbol-name value)))
         (t
          (error (concat "Invalid control letter `%c' (#o%03o, #x%04x)"
                         " in interactive calling string")
                 code code code)))
        (when (eq varies t) (setq tty t))
        (setq args (cons value args)
              shown (cons (if (and (null show) (stringp value)) value show) shown)
              forms (cons (cond ((consp varies) varies)
                                (t (emacs-command-loop--quotify-arg value)))
                          forms)
              pos (1+ eol))))
    ;; The markers followed changes that a minibuffer made to the buffer.
    ;; GNU leaves those of an active region (`R') alone.
    (setq args (nreverse args) forms (nreverse forms))
    (vector (cl-mapcar (lambda (arg form)
                         (if (and (markerp arg)
                                  (memq (car-safe form) '(point mark region-beginning
                                                                region-end)))
                             (marker-position arg)
                           arg))
                       args forms)
            forms tty read-only)))

(defun emacs-command-loop--build-args (spec)
  "Build an args list from an interactive SPEC.

SPEC is the body of `(interactive ...)':
- nil           → no args
- string        → parse a small subset of interactive codes:
                  P (raw prefix), p (numeric prefix), N (number),
                  s (string via read-string), n (number via read-number), and file-name codes f/F/G, and z (coding system).
                  Other codes signal.
- list / form   → eval and return its result as the args list."
  (cond
   ((null spec) nil)
   ((equal spec "p")
    (list (emacs-command-loop--prefix-numeric-value
           emacs-command-loop--current-prefix-arg)))
   ((stringp spec)
    ;; Doc 06 A4: strip leading command modifiers (`*' read-only check,
    ;; `@' select-window, `^' shift-select); the MVP treats them as no-ops.
    (let ((mi 0))
      (while (and (< mi (length spec)) (memq (aref spec mi) '(?* ?@ ?^)))
        (setq mi (1+ mi)))
      (setq spec (substring spec mi)))
    (let ((args nil)
          (lines (save-match-data (split-string spec "\n")))
          (rs (lambda (p) (if (fboundp 'read-string) (read-string p) ""))))
      (dolist (line lines)
        (when (> (length line) 0)
          (let* ((code (aref line 0))
                 (raw-prompt (substring line 1))
                 (prompt (save-match-data
                           (if (and args (string-match "%s" raw-prompt))
                               (apply #'format raw-prompt
                                      (nreverse (copy-sequence args)))
                             raw-prompt))))
            (cond
             ((eq code ?P)
              (push emacs-command-loop--current-prefix-arg args))
             ((eq code ?p)
              (push (emacs-command-loop--prefix-numeric-value
                     emacs-command-loop--current-prefix-arg)
                    args))
             ((eq code ?N)
              (push (or emacs-command-loop--current-prefix-arg
                        (if (fboundp 'read-number) (read-number prompt 0) 0))
                    args))
             ((eq code ?n)
              (push (if (fboundp 'read-number) (read-number prompt 0) 0) args))
             ((memq code '(?s ?M)) (push (funcall rs prompt) args))
             ((eq code ?S) (push (intern (funcall rs prompt)) args))
             ;; callint.c: these codes read with completion and defaults.
             ((and (eq code ?C) (fboundp 'read-command))
              (push (read-command prompt) args))
             ((and (eq code ?v) (fboundp 'read-variable))
              (push (read-variable prompt) args))
             ((and (eq code ?a) (fboundp 'completing-read))
              (push (intern (completing-read prompt obarray #'fboundp t))
                    args))
             ((memq code '(?C ?v)) (push (intern (funcall rs prompt)) args))
             ((and (eq code ?b) (fboundp 'read-buffer))
              (push (read-buffer prompt (current-buffer) t) args))
             ((and (eq code ?B) (fboundp 'read-buffer))
              (push (read-buffer prompt
                                 (and (fboundp 'other-buffer)
                                      (other-buffer (current-buffer)))
                                 nil)
                    args))
             ((and (eq code ?f) (fboundp 'read-file-name))
              (push (read-file-name prompt nil nil 'lambda) args))
             ((and (eq code ?F) (fboundp 'read-file-name))
              (push (read-file-name prompt) args))
             ((and (eq code ?G) (fboundp 'read-file-name))
              (push (read-file-name prompt nil "" nil) args))
             ((and (eq code ?D) (fboundp 'read-directory-name))
              (push (read-directory-name prompt nil default-directory 'lambda)
                    args))
             ((memq code '(?b ?B ?f ?F ?D)) (push (funcall rs prompt) args))
             ((and (eq code ?z) (fboundp 'read-coding-system))
              (push (read-coding-system prompt) args))
             ((eq code ?x) (push (car (read-from-string (funcall rs prompt))) args))
             ((eq code ?X)
              (push (eval (car (read-from-string (funcall rs prompt))) t) args))
             ((eq code ?d)
              (push (cond ((fboundp 'point) (point))
                          ((fboundp 'nelisp-ec-point) (nelisp-ec-point))
                          (t 1))
                    args))
             ((eq code ?m)
              (push (cond ((fboundp 'mark) (mark))
                          ((fboundp 'nelisp-ec-mark) (nelisp-ec-mark))
                          (t nil))
                    args))
             ((eq code ?r)
              (let ((rb (cond ((fboundp 'region-beginning) (region-beginning))
                              ((fboundp 'point) (point)) (t 1)))
                    (re (cond ((fboundp 'region-end) (region-end))
                              ((fboundp 'point) (point)) (t 1))))
                (push (if (markerp rb) (marker-position rb) rb) args)
                (push (if (markerp re) (marker-position re) re) args)))
             ((eq code ?R)
              (if (and (fboundp 'use-region-p) (use-region-p))
                  (let ((rb (region-beginning))
                        (re (region-end)))
                    (push (copy-marker rb) args)
                    (push (copy-marker re) args))
                (push nil args)
                (push nil args)))
             ((eq code ?c)
              (push (if (fboundp 'read-char)
                        (read-char prompt)
                      (emacs-command-loop-read-char prompt))
                    args))
             ((eq code ?k)
              (push (emacs-command-loop-read-key-sequence prompt) args))
             ((eq code ?K)
              (push (emacs-command-loop-read-key-sequence-vector prompt) args))
             ((eq code ?e) (push emacs-command-loop--last-input-event args))
             ((eq code ?i) (push nil args))
             (t (signal 'emacs-command-loop-error
                        (list 'unsupported-interactive-code code)))))))
      (nreverse args)))
   ((or (consp spec) (functionp spec))
    (eval spec t))
   (t nil)))

(defvar emacs-command-loop--undo-point nil
  "Buffer and point at the start of the current command, for undo records.")

(defvar emacs-command-loop--substrate-commands nil)

(defvar emacs-command-loop--undo-point nil
  "Buffer and point at the start of the current command, for undo records.")

(defvar emacs-command-loop--substrate-commands nil)

(defun emacs-command-loop--substrate-form (function)
  (when (symbolp function)
    (let ((entry (assq function emacs-command-loop--substrate-commands)))
      (when (and entry (eq (symbol-function function) (nth 1 entry)))
        (nth 2 entry)))))

(defun emacs-command-loop-call-interactively (function &optional record-flag keys)
  "Phase B.3 MVP: invoke FUNCTION as if interactively from the keyboard.
RECORD-FLAG / KEYS are accepted for API parity.

Reads FUNCTION's interactive form, builds an arg list from the spec,
binds `current-prefix-arg' from the pending `prefix-arg', dispatches
the call, then promotes `this-command' to `last-command'."
  (ignore record-flag keys)
  (let* ((substrate (unless (commandp function t)
                      (or (emacs-command-loop--substrate-form function)
                          (signal 'wrong-type-argument (list 'commandp function)))))
         (prefix (or emacs-command-loop--prefix-arg
                     (and (boundp 'prefix-arg) prefix-arg)))
         (emacs-command-loop--undo-point (or emacs-command-loop--undo-point
                                           (cons (current-buffer) (point))))
         (form (or substrate (interactive-form function)))
         (spec (and (consp form) (cadr form)))
         (emacs-command-loop--current-prefix-arg prefix)
         (current-prefix-arg emacs-command-loop--current-prefix-arg)
         (args (emacs-command-loop--build-args spec)))
    ;; GNU keyboard.c snapshots current-prefix-arg before dispatch and
    ;; clears the pending prefix slot before the command runs.
    (when (boundp 'prefix-arg) (set 'prefix-arg nil))
    (setq emacs-command-loop--prefix-arg nil)
    (unless emacs-command-loop--dispatching-p
      (emacs-command-loop-set-this-command function))
    (let ((result
           (let ((emacs-command-loop--called-interactively t))
             ;; `called-interactively-p' looks for this frame.
             (apply #'funcall-interactively function args))))
      ;; keyboard.c publishes last-prefix-arg after command-execute and
      ;; before post-command-hook.  Prefix commands rely on the previous
      ;; command's value while they run.
      (when (boundp 'last-prefix-arg)
        (set 'last-prefix-arg current-prefix-arg))
      ;; A prefix command can be a GNU Lisp implementation (which writes
      ;; public `prefix-arg') or the local bridge (which writes the
      ;; substrate slot).  Reconcile both through the public command-loop
      ;; state before the next key is read.
      (emacs-command-loop--set-prefix-arg
       (or (and (boundp 'prefix-arg) prefix-arg)
           emacs-command-loop--prefix-arg))
      (unless emacs-command-loop--dispatching-p
        (emacs-command-loop-mark-command-finished))
      result)))

(defun emacs-command-loop-funcall-interactively (function &rest args)
  "Like `funcall' but mark the call interactive for `called-interactively-p'
(Doc 06 A5).  Approximates via dynamic extent (no call-stack frame inspection)."
  (let ((emacs-command-loop--called-interactively t))
    ;; GNU's `funcall-interactively' is a primitive: FUNCTION's caller in the
    ;; backtrace is this function itself.  The `nelisp-backtrace--' name
    ;; keeps the applying frame out of backtraces.
    (if (fboundp 'nelisp-backtrace--apply)
        (nelisp-backtrace--apply function args)
      (apply function args))))

(defun emacs-command-loop-command-execute (cmd &optional record-flag keys special)
  "Phase B.3 MVP: dispatch CMD as a command.

CMD may be:
- a symbol whose function-slot is a command → call-interactively'd
- a lambda / closure with an interactive form → call-interactively'd
- a string or vector keyboard macro → events re-fed into the queue
- anything else → wrong-type-argument

RECORD-FLAG / KEYS / SPECIAL are accepted for API parity."
  (ignore special)
  (cond
   ((or (stringp cmd) (vectorp cmd))
    (let ((i 0) (n (length cmd)))
      (while (< i n)
        (setq emacs-command-loop--unread-events
              (append emacs-command-loop--unread-events
                      (list (aref cmd i))))
        (setq i (1+ i)))
      nil))
   ((or (commandp cmd t) (emacs-command-loop--substrate-form cmd))
    (emacs-command-loop-call-interactively cmd record-flag keys))
   (t (signal 'wrong-type-argument (list 'commandp cmd)))))

;;;; --- command-loop-1 driver (Phase B.4) -----------------------------

(defvar emacs-command-loop--pre-command-hook nil
  "Substrate-internal mirror of `pre-command-hook'.  When the bridge
is loaded, the unprefixed defvar is the canonical place — this
slot is currently unused (= reserved for the standalone path).")

(defvar emacs-command-loop--post-command-hook nil
  "Substrate-internal mirror of `post-command-hook'.  Same notes as
the pre slot.")

(defvar emacs-command-loop--undefined-key-handler nil
  "If non-nil, called with one arg (= the unbound key vector) when
`emacs-command-loop-step' encounters a sequence with no binding.
nil = silently skip and continue.")

(defun emacs-command-loop--lookup-command (key-seq &optional position)
  "Look up KEY-SEQ in the active keymap chain, return the binding.
POSITION is the mouse position of a symbolic-area click, so the
clicked string's `keymap' and `local-map' properties apply."
  (cond
   ((fboundp 'emacs-keymap-key-binding)
    (emacs-keymap-key-binding key-seq nil nil position))
   ((fboundp 'key-binding) (key-binding key-seq))
   (t nil)))

(defvar special-event-map nil
  "Keymap for events handled immediately, outside normal command dispatch
(Doc 06 B4).  When the next pending event is bound here, its binding runs at
once and does not become `this-command'.  nil = no special events.")

(defun emacs-command-loop--maybe-run-special-event ()
  "Run a special event when the next pending event is bound in
`special-event-map'; return non-nil when one was handled.  A no-op (does not
consume input) when `special-event-map' is nil / not a keymap."
  (when (and (boundp 'special-event-map)
             (fboundp 'keymapp) (keymapp special-event-map)
             (fboundp 'emacs-keymap-lookup-key)
             (emacs-command-loop--requeued-p))
    (let* ((ev (emacs-command-loop--pop-event))
           (binding (ignore-errors
                      (emacs-keymap-lookup-key special-event-map (vector ev)))))
      (if (and binding
               (or (functionp binding)
                   (and (symbolp binding) (fboundp binding))))
          (progn (funcall binding) t)
        (push ev emacs-command-loop--unread-events)
        nil))))

(defun emacs-command-loop--recover-command-error (err)
  "Report a recoverable live command error ERR and discard pending input.
The live consumer continues through post-command hooks and completion, as
GNU's interactive command loop does.  Batch callers retain signal propagation."
  (setq emacs-command-loop--last-error err
        emacs-command-loop--unread-events nil
        emacs-command-loop--quit-flag nil
        emacs-command-loop--prefix-arg nil)
  (when (boundp 'quit-flag) (set 'quit-flag nil))
  (when (boundp 'unread-command-events) (set 'unread-command-events nil))
  (when (fboundp 'message)
    (message "%s" (if (memq (car err) '(quit emacs-command-loop-quit))
                       "Quit" (error-message-string err))))
  nil)

(defun emacs-command-loop--select-window-buffer ()
  "Make the selected window's buffer current, as keyboard.c does."
  (let ((buffer (ignore-errors (window-buffer (selected-window)))))
    (when (and (bufferp buffer) (buffer-live-p buffer)
               (not (eq buffer (current-buffer))))
      (set-buffer buffer))))

(defun emacs-command-loop-step ()
  "Run one command-loop iteration:
1. read-key-sequence to consume events from the queue,
2. look up the resulting binding,
3. run `pre-command-hook',
4. dispatch via `command-execute' (= which calls `call-interactively'),
5. run `post-command-hook'.
Live standalone consumers recover from command errors and quits; queue-only
batch callers propagate them.  Returns the command result, or `special-event'
when a `special-event-map' binding was handled (Doc 06 B4)."
  ;; A standalone live input provider belongs to an interactive consumer.
  ;; Keep its messages in the shared echo/log owner, restoring batch mode
  ;; after this iteration.  Queue-only batch probes keep their batch value.
  (let* ((live (and (fboundp 'nelisp--write-stdout-bytes)
                    emacs-command-loop-input-poll-function))
         (noninteractive (if live nil noninteractive)))
    ;; keyboard.c command_loop_1: each command starts in the selected
    ;; window's buffer, whatever buffer the previous command left current.
    (when live
      (emacs-command-loop--select-window-buffer))
    (if (emacs-command-loop--maybe-run-special-event)
        'special-event
      (let* ((emacs-command-loop--dispatching-p t)
             (vec (emacs-command-loop--read-keys-vec nil nil t))
             ;; keyboard.c read_char clears an echo-area message once
             ;; input arrives, so it lasts only until the next key (the
             ;; key-dispatch path below does the same before its hooks).
             (_cleared (when (and live (fboundp 'message)) (message nil)))
             (binding (or emacs-command-loop--sequence-command
                          (emacs-command-loop--lookup-command
                           vec emacs-command-loop--last-read-position))))
        (cond
         ((or (and (fboundp 'emacs-keymap-keymapp)
                   (emacs-keymap-keymapp binding))
              (and (fboundp 'keymapp) (keymapp binding)))
          ;; Should not happen — read-keys-vec stops on non-keymap.
          nil)
         ((null binding)
          (when emacs-command-loop--undefined-key-handler
            (funcall emacs-command-loop--undefined-key-handler vec))
          nil)
         (t
          (setq emacs-command-loop-command-serial
                (1+ emacs-command-loop-command-serial))
          (emacs-command-loop-set-this-command binding)
          (emacs-command-loop-safe-run-hooks 'pre-command-hook)
          (emacs-command-loop--undo-before-command)
          (prog1
              (if live
                  (condition-case err
                      (emacs-command-loop-command-execute binding)
                    ((error quit)
                     (emacs-command-loop--recover-command-error err)))
                (emacs-command-loop-command-execute binding))
            (emacs-command-loop-safe-run-hooks 'post-command-hook)
            (emacs-command-loop-mark-command-finished))))))))

(defun emacs-command-loop-drain ()
  "Run `emacs-command-loop-step' until the unread queue is empty.
Pure drain — does NOT catch quit signals.  Use
`emacs-command-loop-1' for the quit-aware variant.
Returns the number of commands executed."
  (let ((n 0))
    (while (emacs-command-loop-pending-p)
      (emacs-command-loop-step)
      (setq n (1+ n)))
    n))

(defun emacs-command-loop-1 ()
  "Phase B.4 + B.6: drain the unread queue, swallowing `quit' so the
loop continues across user `keyboard-quit' / `C-g' presses.
Each `quit' clears the substrate `quit-flag' and counts as one
iteration.  Returns the iteration count.

Track X (2026-05-04): also swallows `end-of-buffer' /
`beginning-of-buffer' (= signaled by `forward-char' / `backward-char'
when point is at the edge), surfacing them as a soft echo-area message
instead of letting them propagate to the Layer-1 eval-error printer
(= what produced the user-visible \"nelisp: eval error:
args-out-of-range\" before)."
  (let ((n 0))
    (while (emacs-command-loop-pending-p)
      (condition-case _err
          (progn (when (and (bound-and-true-p executing-kbd-macro)
                            (fboundp 'clear-this-command-keys))
                   (clear-this-command-keys t))
                 (emacs-command-loop-step)
                 (setq n (1+ n)))
        (quit
         (setq emacs-command-loop--quit-flag nil
               n (1+ n)))
        (emacs-command-loop-quit
         (setq emacs-command-loop--quit-flag nil
               n (1+ n)))
        (end-of-buffer
         (when (fboundp 'message)
           (message "End of buffer"))
         (setq n (1+ n)))
        (beginning-of-buffer
         (when (fboundp 'message)
           (message "Beginning of buffer"))
         (setq n (1+ n)))
        (error
         ;; keyboard.c cmd_error: an error inside a recursive edit ends the
         ;; running keyboard macro and is reported, and the loop starts over.
         (if (not (and (> emacs-command-loop--recursion-depth 0)
                       (bound-and-true-p executing-kbd-macro)))
             (signal (car _err) (cdr _err))
           (setq executing-kbd-macro nil)
           (when (and (boundp 'command-error-function) command-error-function)
             (funcall command-error-function _err "" nil))
           (emacs-command-loop-safe-run-hooks 'post-command-hook)
           (setq n (1+ n))))))
    n))

;;;; --- recursive-edit / quit (Phase B.6) -----------------------------

(defvar emacs-command-loop--recursion-depth 0
  "Number of `recursive-edit' frames currently on the stack.")

(defun emacs-command-loop-keyboard-quit ()
  "Phase B.6: signal `quit'.

When dispatched from inside `command-loop-1' the signal unwinds
back to the loop's `condition-case', which sets `quit-flag = nil'
and continues.  When dispatched from inside `recursive-edit' the
signal unwinds the same way without exiting the recursive-edit
frame (= matches Emacs behaviour: C-g aborts the command, not the
edit session)."
  (signal 'quit nil))

(defun emacs-command-loop-recursive-edit ()
  "Phase B.6: enter a nested command-loop.

Increments `recursion-depth' for the duration, runs the loop
until the queue empties or `exit-recursive-edit' / `abort-
recursive-edit' throws out.  Returns nil on normal exit, the
abort sentinel (= 'aborted) on abort."
  (let ((emacs-command-loop--recursion-depth
         (1+ emacs-command-loop--recursion-depth)))
    (catch 'emacs-command-loop-exit
      ;; keyboard.c command_loop_1 runs the hook once on entry.
      (when (bound-and-true-p post-command-hook)
        (with-demoted-errors "Error in post-command-hook: %S"
          (run-hooks 'post-command-hook)))
      (emacs-command-loop-1)
      nil)))

(defun emacs-command-loop-exit-recursive-edit ()
  "Phase B.6: throw out of the most recent `recursive-edit' frame."
  (if (zerop emacs-command-loop--recursion-depth)
      (signal 'emacs-command-loop-error
              '(no-recursive-edit-active))
    (throw 'emacs-command-loop-exit nil)))

(defun emacs-command-loop-abort-recursive-edit ()
  "Phase B.6: throw out with the `aborted' sentinel.
If no recursive-edit is active, signal `quit' instead."
  (if (zerop emacs-command-loop--recursion-depth)
      (signal 'quit nil)
    (throw 'emacs-command-loop-exit 'aborted)))

(defun emacs-command-loop-top-level ()
  "Phase B.6: drain at the top-level.
Resets state first, then runs `command-loop-1'.  Real Emacs'
top-level throws to a tag set by the C `Frecursive_edit', but
under our drain semantics a reset+drain captures the intent."
  (emacs-command-loop-reset)
  (emacs-command-loop-1))

(defun emacs-command-loop-recursion-depth ()
  "Return the current `recursive-edit' nesting depth."
  emacs-command-loop--recursion-depth)

;;;; --- prefix-arg setters (Phase B.5) ---------------------------------

(defun emacs-command-loop-universal-argument ()
  "Phase B.5: bind a transient prefix-arg.

- prefix-arg nil  → '(4)
- prefix-arg '-   → '(-4)
- prefix-arg (N)  → list of (* 4 N)   (= C-u C-u multiplies)
- otherwise       → '(4)

Reads `emacs-command-loop--current-prefix-arg' (= the incoming
prefix arg captured by `call-interactively') and writes back to
`emacs-command-loop--prefix-arg' so the next command sees it."
  (let ((prev emacs-command-loop--current-prefix-arg))
    (emacs-command-loop--set-prefix-arg
     (cond
           ((null prev) '(4))
           ((eq prev '-) '(-4))
           ((and (consp prev) (integerp (car prev)))
            (list (* 4 (car prev))))
           (t '(4))))))

(defun emacs-command-loop-digit-argument (arg)
  "Phase B.5: append a decimal digit to the prefix-arg.

ARG comes from the interactive `P' spec (= the incoming prefix);
the digit value is derived from `last-command-event' (= masked to
the low 7 bits to drop modifiers, then the digit char value)."
  (let* ((event (or emacs-command-loop--last-command-event 0))
         (digit (when (integerp event)
                  (- (logand event #x7f) ?0))))
    (when (and digit (<= 0 digit) (<= digit 9))
      (emacs-command-loop--set-prefix-arg
       (cond
             ((integerp arg)
              (if (>= arg 0)
                  (+ (* 10 arg) digit)
                (- (* 10 arg) digit)))
             ((eq arg '-)
              (if (zerop digit) '- (- digit)))
             ((consp arg)
              ;; (4) etc. — first digit replaces the universal-arg list.
              digit)
             (t digit))))))

(defun emacs-command-loop-negative-argument (arg)
  "Phase B.5: flip the sign of the pending prefix-arg."
  (emacs-command-loop--set-prefix-arg
   (cond
         ((integerp arg) (- arg))
         ((eq arg '-) nil)
         (t '-))))

(defconst emacs-command-loop-gui-extended-command-candidate-names
  '(
    "find-file"
    "same-window-prefix"
    "other-window-prefix"
    "other-frame-prefix"
    "project-other-window-command"
    "project-other-frame-command"
    "project-other-tab-command"
    "find-file-other-window"
    "find-file-other-frame"
    "find-file-other-tab"
    "project-shell"
    "project-eshell"
    "project-or-external-find-file"
    "project-find-file"
    "project-find-dir"
    "project-dired"
    "project-any-command"
    "project-execute-extended-command"
    "project-switch-project"
    "find-file-read-only"
    "find-file-read-only-other-window"
    "find-file-read-only-other-frame"
    "find-file-read-only-other-tab"
    "find-alternate-file"
    "list-directory"
    "dired"
    "dired-jump"
    "dired-jump-other-window"
    "dired-other-window"
    "dired-other-frame"
    "dired-other-tab"
    "dired-mark"
    "dired-unmark"
    "dired-flag-file-deletion"
    "dired-do-flagged-delete"
    "dired-do-rename"
    "dired-do-copy"
    "org-todo"
    "org-narrow-to-subtree"
    "org-table-next-field"
    "org-capture"
    "org-agenda"
    "org-roam-id-open"
    "org-open-at-point"
    "magit-status"
    "magit-stage-file"
    "magit-unstage-file"
    "magit-commit"
    "magit-diff"
    "magit-log"
    "Info-next"
    "Info-prev"
    "Info-up"
    "customize-variable"
    "customize-save-variable"
    "org-cycle"
    "org-shifttab"
    "org-table-align"
    "vc-root-diff"
    "vc-edit-next-command"
    "vc-next-action"
    "ispell-word"
    "eww-search-words"
    "compose-mail"
    "compose-mail-other-window"
    "compose-mail-other-frame"
    "calc-dispatch"
    "2C-command"
    "2C-two-columns"
    "2C-associate-buffer"
    "2C-split"
    "emoji-zoom-increase"
    "emoji-zoom-decrease"
    "emoji-zoom-reset"
    "emoji-describe"
    "emoji-insert"
    "emoji-list"
    "emoji-recent"
    "emoji-search"
    "add-change-log-entry-other-window"
    "insert-file"
    "insert-buffer"
    "save-buffer"
    "basic-save-buffer"
    "save-some-buffers"
    "revert-buffer"
    "revert-buffer-quick"
    "point-to-register"
    "jump-to-register"
    "frameset-to-register"
    "window-configuration-to-register"
    "copy-to-register"
    "insert-register"
    "number-to-register"
    "increment-register"
    "bookmark-set"
    "bookmark-set-no-overwrite"
    "bookmark-jump"
    "bookmark-bmenu-list"
    "copy-rectangle-to-register"
    "copy-rectangle-as-kill"
    "rectangle-number-lines"
    "kill-rectangle"
    "delete-rectangle"
    "clear-rectangle"
    "open-rectangle"
    "string-rectangle"
    "yank-rectangle"
    "write-file"
    "expand-abbrev"
    "add-global-abbrev"
    "add-mode-abbrev"
    "inverse-add-global-abbrev"
    "inverse-add-mode-abbrev"
    "abbrev-prefix-mark"
    "expand-jump-to-next-slot"
    "expand-jump-to-previous-slot"
    "switch-to-buffer"
    "switch-to-buffer-other-window"
    "switch-to-buffer-other-frame"
    "switch-to-buffer-other-tab"
    "project-switch-to-buffer"
    "display-buffer"
    "display-buffer-other-frame"
    "rename-buffer"
    "rename-uniquely"
    "clone-buffer"
    "clone-indirect-buffer-other-window"
    "kill-buffer"
    "kill-buffer-and-window"
    "list-buffers"
    "project-list-buffers"
    "project-kill-buffers"
    "project-any-command"
    "project-execute-extended-command"
    "project-other-window-command"
    "project-other-frame-command"
    "project-other-tab-command"
    "project-switch-project"
    "occur"
    "imenu"
    "keyboard-escape-quit"
    "exit-recursive-edit"
    "abort-recursive-edit"
    "goto-line"
    "goto-line-relative"
    "narrow-to-defun"
    "narrow-to-region"
    "narrow-to-page"
    "widen"
    "move-to-column"
    "eval-last-sexp"
    "shell-command"
    "project-shell-command"
    "project-async-shell-command"
    "project-compile"
    "project-or-external-find-regexp"
    "project-find-regexp"
    "project-query-replace-regexp"
    "project-vc-dir"
    "vc-diff"
    "vc-print-log"
    "eval-expression"
    "font-lock-update"
    "insert-char"
    "text-scale-adjust"
    "global-text-scale-adjust"
    "suspend-frame"
    "tmm-menubar"
    "set-selective-display"
    "toggle-input-method"
    "activate-transient-input-method"
    "set-input-method"
    "set-file-name-coding-system"
    "set-next-selection-coding-system"
    "universal-coding-system-argument"
    "set-buffer-file-coding-system"
    "set-keyboard-coding-system"
    "set-language-environment"
    "set-buffer-process-coding-system"
    "revert-buffer-with-coding-system"
    "set-terminal-coding-system"
    "set-selection-coding-system"
    "highlight-symbol-at-point"
    "highlight-regexp"
    "highlight-phrase"
    "highlight-lines-matching-regexp"
    "unhighlight-regexp"
    "hi-lock-find-patterns"
    "hi-lock-write-interactive-patterns"
    "kmacro-start-macro"
    "kmacro-end-macro"
    "kmacro-end-and-call-macro"
    "kbd-macro-query"
    "kmacro-keymap"
    "kmacro-delete-ring-head"
    "kmacro-edit-macro-repeat"
    "kmacro-set-format"
    "kmacro-end-or-call-macro-repeat"
    "kmacro-call-ring-2nd-repeat"
    "kmacro-cycle-ring-next"
    "kmacro-cycle-ring-previous"
    "kmacro-swap-ring"
    "kmacro-view-macro-repeat"
    "kmacro-edit-macro"
    "kmacro-step-edit-macro"
    "kmacro-bind-to-key"
    "kmacro-redisplay"
    "edit-kbd-macro"
    "kmacro-edit-lossage"
    "kmacro-name-last-macro"
    "apply-macro-to-region-lines"
    "kmacro-to-register"
    "replace-string"
    "replace-regexp"
    "query-replace"
    "query-replace-regexp"
    "goto-char"
    "describe-function"
    "describe-variable"
    "describe-key"
    "describe-key-briefly"
    "describe-bindings"
    "help-for-help"
    "describe-coding-system"
    "describe-input-method"
    "describe-language-environment"
    "apropos-command"
    "apropos-documentation"
    "view-echo-area-messages"
    "about-emacs"
    "describe-copying"
    "view-emacs-debugging"
    "view-external-packages"
    "view-emacs-FAQ"
    "view-emacs-news"
    "describe-distribution"
    "view-emacs-problems"
    "view-emacs-todo"
    "describe-no-warranty"
    "describe-gnu-project"
    "view-hello-file"
    "view-lossage"
    "describe-mode"
    "describe-symbol"
    "help-quit"
    "describe-syntax"
    "help-with-tutorial"
    "display-local-help"
    "help-find-source"
    "help-quick-toggle"
    "search-forward-help-for-help"
    "xref-go-back"
    "xref-go-forward"
    "xref-find-definitions"
    "xref-find-references"
    "xref-find-apropos"
    "xref-find-definitions-other-window"
    "xref-find-definitions-other-frame"
    "next-error"
    "previous-error"
    "repeat-complex-command"
    "info"
    "info-other-window"
    "info-emacs-manual"
    "info-display-manual"
    "view-order-manuals"
    "Info-goto-emacs-command-node"
    "Info-goto-emacs-key-command-node"
    "info-lookup-symbol"
    "describe-package"
    "finder-by-keyword"
    "where-is"
    "describe-command"
    "what-cursor-position"
    "universal-argument"
    "digit-argument"
    "negative-argument"
    "forward-char"
    "backward-char"
    "beginning-of-buffer"
    "end-of-buffer"
    "beginning-of-line"
    "back-to-indentation"
    "end-of-line"
    "next-line"
    "previous-line"
    "set-goal-column"
    "scroll-up-command"
    "scroll-down-command"
    "scroll-left"
    "scroll-right"
    "scroll-other-window"
    "scroll-other-window-down"
    "recenter-top-bottom"
    "move-to-window-line-top-bottom"
    "reposition-window"
    "recenter-other-window"
    "isearch-forward"
    "isearch-backward"
    "isearch-forward-regexp"
    "isearch-backward-regexp"
    "isearch-forward-symbol-at-point"
    "isearch-forward-thing-at-point"
    "isearch-forward-symbol"
    "isearch-forward-word"
    "indent-region"
    "delete-other-windows"
    "delete-window"
    "split-window-right"
    "split-window-below"
    "balance-windows"
    "shrink-window-if-larger-than-buffer"
    "fit-window-to-buffer"
    "delete-windows-on"
    "split-root-window-below"
    "split-root-window-right"
    "tear-off-window"
    "toggle-window-dedicated"
    "quit-window"
    "window-toggle-side-windows"
    "enlarge-window"
    "shrink-window-horizontally"
    "enlarge-window-horizontally"
    "other-window"
    "forward-word"
    "backward-word"
    "beginning-of-defun"
    "forward-sexp"
    "backward-sexp"
    "end-of-defun"
    "mark-defun"
    "mark-sexp"
    "kill-sexp"
    "down-list"
    "forward-list"
    "backward-list"
    "transpose-sexps"
    "backward-up-list"
    "kill-word"
    "backward-kill-word"
    "zap-to-char"
    "dabbrev-expand"
    "dabbrev-completion"
    "complete-symbol"
    "transpose-words"
    "insert-parentheses"
    "move-past-close-and-reindent"
    "transpose-lines"
    "mark-word"
    "count-words-region"
    "count-lines-page"
    "forward-paragraph"
    "backward-paragraph"
    "mark-paragraph"
    "fill-paragraph"
    "set-fill-column"
    "set-fill-prefix"
    "comment-set-column"
    "forward-sentence"
    "backward-sentence"
    "kill-sentence"
    "backward-kill-sentence"
    "transpose-chars"
    "delete-horizontal-space"
    "cycle-spacing"
    "not-modified"
    "just-one-space"
    "delete-indentation"
    "comment-line"
    "comment-dwim"
    "upcase-word"
    "downcase-word"
    "capitalize-word"
    "upcase-region"
    "downcase-region"
    "capitalize-region"
    "sort-lines"
    "delete-char"
    "delete-backward-char"
    "self-insert-command"
    "quoted-insert"
    "indent-for-tab-command"
    "tab-to-tab-stop"
    "newline"
    "electric-newline-and-maybe-indent"
    "default-indent-new-line"
    "open-line"
    "split-line"
    "delete-blank-lines"
    "kill-line"
    "kill-whole-line"
    "yank"
    "yank-pop"
    "set-mark-command"
    "exchange-point-and-mark"
    "pop-global-mark"
    "rectangle-mark-mode"
    "toggle-truncate-lines"
    "mark-whole-buffer"
    "mark-page"
    "backward-page"
    "forward-page"
    "indent-rigidly"
    "delete-region"
    "kill-region"
    "copy-region-as-kill"
    "kill-ring-save"
    "append-next-kill"
    "undo"
    "undo-redo"
    "delete-trailing-whitespace"
    "untabify"
    )
  "Curated GUI M-x command candidate names.
Standalone NeLisp cannot reliably enumerate `obarray' with
`mapatoms' / `commandp', so this seed preserves GUI bridge
completion coverage while command semantics move into runtime.")

;;;###autoload
(defun emacs-command-loop-gui-extended-command-candidates ()
  "Return newline-separated GUI M-x command candidates."
  (let ((out "")
        (names emacs-command-loop-gui-extended-command-candidate-names))
    (while names
      (setq out (concat out (car names) "\n"))
      (setq names (cdr names)))
    out))

(defconst emacs-command-loop-gui-command-registry-names
  '(
    "execute-extended-command"
    "execute-extended-command-for-buffer"
    "describe-function"
    "describe-variable"
    "describe-key"
    "describe-key-briefly"
    "describe-bindings"
    "help-for-help"
    "describe-coding-system"
    "describe-input-method"
    "describe-language-environment"
    "apropos-command"
    "apropos-documentation"
    "view-echo-area-messages"
    "scratch-buffer"
    "messages-buffer"
    "warnings-buffer"
    "about-emacs"
    "describe-copying"
    "view-emacs-debugging"
    "view-external-packages"
    "view-emacs-FAQ"
    "view-emacs-news"
    "describe-distribution"
    "view-emacs-problems"
    "view-emacs-todo"
    "describe-no-warranty"
    "describe-gnu-project"
    "view-hello-file"
    "view-lossage"
    "describe-mode"
    "describe-symbol"
    "help-quit"
    "describe-syntax"
    "help-with-tutorial"
    "display-local-help"
    "help-find-source"
    "help-quick-toggle"
    "search-forward-help-for-help"
    "eval-last-sexp"
    "eval-expression"
    "font-lock-update"
    "insert-char"
    "text-scale-adjust"
    "global-text-scale-adjust"
    "suspend-frame"
    "tmm-menubar"
    "set-selective-display"
    "toggle-input-method"
    "activate-transient-input-method"
    "set-input-method"
    "set-file-name-coding-system"
    "set-next-selection-coding-system"
    "universal-coding-system-argument"
    "set-buffer-file-coding-system"
    "set-keyboard-coding-system"
    "set-language-environment"
    "set-buffer-process-coding-system"
    "revert-buffer-with-coding-system"
    "set-terminal-coding-system"
    "set-selection-coding-system"
    "highlight-symbol-at-point"
    "highlight-regexp"
    "highlight-phrase"
    "highlight-lines-matching-regexp"
    "unhighlight-regexp"
    "hi-lock-find-patterns"
    "hi-lock-write-interactive-patterns"
    "emoji-zoom-increase"
    "emoji-zoom-decrease"
    "emoji-zoom-reset"
    "emoji-describe"
    "emoji-insert"
    "emoji-list"
    "emoji-recent"
    "emoji-search"
    "kmacro-start-macro"
    "kmacro-end-macro"
    "kmacro-end-and-call-macro"
    "kbd-macro-query"
    "kmacro-set-counter"
    "kmacro-add-counter"
    "kmacro-insert-counter"
    "kmacro-keymap"
    "kmacro-delete-ring-head"
    "kmacro-edit-macro-repeat"
    "kmacro-set-format"
    "kmacro-end-or-call-macro-repeat"
    "kmacro-call-ring-2nd-repeat"
    "kmacro-cycle-ring-next"
    "kmacro-cycle-ring-previous"
    "kmacro-swap-ring"
    "kmacro-view-macro-repeat"
    "kmacro-edit-macro"
    "kmacro-step-edit-macro"
    "kmacro-bind-to-key"
    "kmacro-redisplay"
    "edit-kbd-macro"
    "kmacro-edit-lossage"
    "kmacro-name-last-macro"
    "apply-macro-to-region-lines"
    "kmacro-to-register"
    "xref-go-back"
    "xref-go-forward"
    "xref-find-definitions"
    "xref-find-references"
    "xref-find-apropos"
    "xref-find-definitions-other-window"
    "xref-find-definitions-other-frame"
    "next-error"
    "previous-error"
    "repeat-complex-command"
    "info"
    "info-other-window"
    "info-emacs-manual"
    "info-display-manual"
    "view-order-manuals"
    "Info-goto-emacs-command-node"
    "Info-goto-emacs-key-command-node"
    "info-lookup-symbol"
    "describe-package"
    "finder-by-keyword"
    "where-is"
    "describe-command"
    "what-cursor-position"
    "shell-command"
    "shell-command-on-region"
    "async-shell-command"
    "project-shell-command"
    "project-async-shell-command"
    "project-shell"
    "project-eshell"
    "project-compile"
    "project-find-regexp"
    "project-or-external-find-regexp"
    "project-vc-dir"
    "vc-diff"
    "vc-print-log"
    "repeat"
    "universal-argument"
    "digit-argument"
    "negative-argument"
    "find-file"
    "same-window-prefix"
    "other-window-prefix"
    "other-tab-prefix"
    "other-frame-prefix"
    "find-file-other-window"
    "find-file-other-frame"
    "find-file-other-tab"
    "project-or-external-find-file"
    "project-find-file"
    "project-find-dir"
    "project-dired"
    "project-any-command"
    "project-execute-extended-command"
    "project-other-window-command"
    "project-other-tab-command"
    "project-other-frame-command"
    "project-switch-project"
    "add-change-log-entry-other-window"
    "find-file-read-only"
    "find-file-read-only-other-window"
    "find-file-read-only-other-frame"
    "find-file-read-only-other-tab"
    "toggle-read-only"
    "read-only-mode"
    "find-alternate-file"
    "list-directory"
    "dired"
    "dired-jump"
    "dired-jump-other-window"
    "dired-other-window"
    "dired-other-frame"
    "dired-other-tab"
    "compose-mail"
    "compose-mail-other-window"
    "compose-mail-other-frame"
    "calc-dispatch"
    "2C-command"
    "2C-two-columns"
    "2C-associate-buffer"
    "2C-split"
    "insert-file"
    "insert-buffer"
    "point-to-register"
    "jump-to-register"
    "frameset-to-register"
    "window-configuration-to-register"
    "copy-to-register"
    "insert-register"
    "number-to-register"
    "increment-register"
    "bookmark-set"
    "bookmark-set-no-overwrite"
    "bookmark-jump"
    "bookmark-bmenu-list"
    "write-file"
    "save-buffer"
    "basic-save-buffer"
    "save-some-buffers"
    "revert-buffer"
    "revert-buffer-quick"
    "forward-char"
    "backward-char"
    "beginning-of-buffer"
    "end-of-buffer"
    "beginning-of-line"
    "back-to-indentation"
    "end-of-line"
    "move-beginning-of-line"
    "move-end-of-line"
    "goto-line"
    "goto-line-relative"
    "goto-char"
    "move-to-column"
    "narrow-to-defun"
    "narrow-to-region"
    "narrow-to-page"
    "widen"
    "next-line"
    "previous-line"
    "set-goal-column"
    "scroll-up-command"
    "scroll-down-command"
    "scroll-left"
    "scroll-right"
    "tab-new"
    "tab-new-to"
    "tab-group"
    "tab-undo"
    "tab-move"
    "tab-move-to"
    "tab-close"
    "tab-close-other"
    "tab-detach"
    "tab-window-detach"
    "delete-frame"
    "delete-other-frames"
    "make-frame-command"
    "other-frame"
    "clone-frame"
    "undelete-frame"
    "tab-next"
    "tab-previous"
    "tab-duplicate"
    "tab-switch"
    "tab-rename"
    "scroll-other-window"
    "scroll-other-window-down"
    "recenter-top-bottom"
    "move-to-window-line-top-bottom"
    "reposition-window"
    "recenter-other-window"
    "isearch-forward"
    "isearch-backward"
    "isearch-forward-regexp"
    "isearch-backward-regexp"
    "isearch-forward-symbol-at-point"
    "isearch-forward-thing-at-point"
    "isearch-forward-symbol"
    "isearch-forward-word"
    "replace-string"
    "replace-regexp"
    "query-replace"
    "query-replace-regexp"
    "project-query-replace-regexp"
    "switch-to-buffer"
    "switch-to-buffer-other-window"
    "switch-to-buffer-other-frame"
    "switch-to-buffer-other-tab"
    "project-switch-to-buffer"
    "display-buffer"
    "display-buffer-other-frame"
    "rename-buffer"
    "rename-uniquely"
    "clone-buffer"
    "clone-indirect-buffer-other-window"
    "kill-buffer"
    "kill-buffer-and-window"
    "project-kill-buffers"
    "list-buffers"
    "project-list-buffers"
    "occur"
    "imenu"
    "save-buffers-kill-terminal"
    "save-buffers-kill-emacs"
    "kill-emacs"
    "keyboard-quit"
    "keyboard-escape-quit"
    "exit-recursive-edit"
    "abort-recursive-edit"
    "delete-other-windows"
    "delete-window"
    "split-window-right"
    "split-window-below"
    "balance-windows"
    "shrink-window-if-larger-than-buffer"
    "fit-window-to-buffer"
    "delete-windows-on"
    "split-root-window-below"
    "split-root-window-right"
    "tear-off-window"
    "toggle-window-dedicated"
    "quit-window"
    "dired-mark"
    "dired-unmark"
    "dired-flag-file-deletion"
    "dired-do-flagged-delete"
    "dired-do-rename"
    "dired-do-copy"
    "org-todo"
    "org-narrow-to-subtree"
    "org-table-next-field"
    "org-capture"
    "org-agenda"
    "org-roam-id-open"
    "org-open-at-point"
    "magit-status"
    "magit-stage-file"
    "magit-unstage-file"
    "magit-commit"
    "magit-diff"
    "magit-log"
    "Info-next"
    "Info-prev"
    "Info-up"
    "customize-variable"
    "customize-save-variable"
    "org-cycle"
    "org-shifttab"
    "org-table-align"
    "org-metaright"
    "org-metaleft"
    "vc-root-diff"
    "vc-edit-next-command"
    "vc-next-action"
    "ispell-word"
    "eww-search-words"
    "window-toggle-side-windows"
    "enlarge-window"
    "shrink-window-horizontally"
    "enlarge-window-horizontally"
    "other-window"
    "forward-word"
    "backward-word"
    "beginning-of-defun"
    "forward-sexp"
    "backward-sexp"
    "end-of-defun"
    "mark-defun"
    "mark-sexp"
    "kill-sexp"
    "down-list"
    "forward-list"
    "backward-list"
    "transpose-sexps"
    "backward-up-list"
    "kill-word"
    "backward-kill-word"
    "zap-to-char"
    "expand-abbrev"
    "add-global-abbrev"
    "add-mode-abbrev"
    "inverse-add-global-abbrev"
    "inverse-add-mode-abbrev"
    "abbrev-prefix-mark"
    "expand-jump-to-next-slot"
    "expand-jump-to-previous-slot"
    "dabbrev-expand"
    "dabbrev-completion"
    "complete-symbol"
    "transpose-words"
    "insert-parentheses"
    "move-past-close-and-reindent"
    "transpose-lines"
    "mark-word"
    "count-words-region"
    "count-lines-page"
    "forward-paragraph"
    "backward-paragraph"
    "mark-paragraph"
    "fill-paragraph"
    "set-fill-column"
    "set-fill-prefix"
    "comment-set-column"
    "forward-sentence"
    "backward-sentence"
    "kill-sentence"
    "backward-kill-sentence"
    "transpose-chars"
    "delete-horizontal-space"
    "cycle-spacing"
    "not-modified"
    "just-one-space"
    "delete-indentation"
    "comment-line"
    "comment-dwim"
    "upcase-word"
    "downcase-word"
    "capitalize-word"
    "upcase-region"
    "downcase-region"
    "capitalize-region"
    "sort-lines"
    "delete-char"
    "backward-delete-char"
    "delete-backward-char"
    "self-insert-command"
    "quoted-insert"
    "indent-for-tab-command"
    "tab-to-tab-stop"
    "indent-region"
    "indent-rigidly"
    "newline"
    "electric-newline-and-maybe-indent"
    "default-indent-new-line"
    "open-line"
    "split-line"
    "delete-blank-lines"
    "kill-line"
    "kill-whole-line"
    "yank"
    "yank-pop"
    "set-mark-command"
    "exchange-point-and-mark"
    "pop-global-mark"
    "rectangle-mark-mode"
    "toggle-truncate-lines"
    "mark-whole-buffer"
    "mark-page"
    "backward-page"
    "forward-page"
    "delete-region"
    "kill-region"
    "copy-region-as-kill"
    "kill-ring-save"
    "copy-rectangle-to-register"
    "copy-rectangle-as-kill"
    "rectangle-number-lines"
    "kill-rectangle"
    "delete-rectangle"
    "clear-rectangle"
    "open-rectangle"
    "string-rectangle"
    "yank-rectangle"
    "append-next-kill"
    "undo"
    "undo-redo"
    "delete-trailing-whitespace"
    "untabify"
    ;; Toolbar menu-open no-op: the GUI bridge assigns `ignore' to
    ;; `files--bridge-command' when a click only expands a submenu (no
    ;; command should run).  Registered here so the runtime registry is
    ;; congruent with the bridge's command set and the bridge fallback
    ;; can later be dropped in favour of the runtime recognition path.
    "ignore"
    )
  "Curated GUI bridge command names accepted by commandp.
This preserves bridge command coverage while the command-loop
runtime becomes the owner of command recognition policy.")

;;;###autoload
(defun emacs-command-loop-gui-command-registered-p (&optional command)
  "Return non-nil when COMMAND is a known GUI bridge command.
When COMMAND is nil, use `emacs-command-loop-gui-command'."
  (let* ((command (or command emacs-command-loop-gui-command))
         (name (cond
                ((symbolp command) (symbol-name command))
                ((stringp command) command)
                (t nil))))
    (and name
         (member name emacs-command-loop-gui-command-registry-names)
         t)))

;;;###autoload
(defun emacs-command-loop-gui-command-accepted-p (&optional command)
  "Return non-nil when COMMAND can be dispatched by GUI command execution.
This is the command recognition policy shared by the GUI bridge adapter
and the runtime command loop.  It accepts the curated bridge registry and
runtime-loaded function symbols, without consulting the GUI backend to
avoid recursive `commandp' callbacks."
  (let ((command (or command emacs-command-loop-gui-command)))
    (or (emacs-command-loop-gui-command-registered-p command)
        (and (symbolp command) (fboundp command))
        (functionp command))))


(defconst emacs-command-loop-gui-read-only-command-names
  '(
    "insert-file"
    "insert-buffer"
    "insert-register"
    "number-to-register"
    "increment-register"
    "bookmark-set"
    "bookmark-set-no-overwrite"
    "bookmark-jump"
    "bookmark-bmenu-list"
    "emoji-list"
    "emoji-recent"
    "emoji-search"
    "emoji-describe"
    "emoji-zoom-increase"
    "emoji-zoom-decrease"
    "emoji-zoom-reset"
    "text-scale-adjust"
    "global-text-scale-adjust"
    "suspend-frame"
    "tmm-menubar"
    "repeat"
    "write-file"
    "save-buffer"
    "basic-save-buffer"
    "kill-word"
    "kill-sexp"
    "backward-kill-word"
    "zap-to-char"
    "dabbrev-expand"
    "dabbrev-completion"
    "complete-symbol"
    "transpose-words"
    "transpose-sexps"
    "insert-parentheses"
    "move-past-close-and-reindent"
    "transpose-lines"
    "fill-paragraph"
    "kill-sentence"
    "backward-kill-sentence"
    "transpose-chars"
    "delete-horizontal-space"
    "cycle-spacing"
    "just-one-space"
    "delete-indentation"
    "comment-line"
    "comment-dwim"
    "upcase-word"
    "downcase-word"
    "capitalize-word"
    "upcase-region"
    "downcase-region"
    "capitalize-region"
    "sort-lines"
    "delete-char"
    "backward-delete-char"
    "delete-backward-char"
    "self-insert-command"
    "quoted-insert"
    "indent-for-tab-command"
    "tab-to-tab-stop"
    "indent-region"
    "indent-rigidly"
    "newline"
    "electric-newline-and-maybe-indent"
    "default-indent-new-line"
    "open-line"
    "split-line"
    "delete-blank-lines"
    "kill-line"
    "kill-whole-line"
    "yank"
    "yank-pop"
    "delete-region"
    "kill-region"
    "kill-rectangle"
    "rectangle-number-lines"
    "delete-rectangle"
    "clear-rectangle"
    "open-rectangle"
    "string-rectangle"
    "yank-rectangle"
    "replace-string"
    "replace-regexp"
    "query-replace"
    "query-replace-regexp"
    "project-query-replace-regexp"
    "undo"
    "undo-redo"
    "delete-trailing-whitespace"
    "untabify"
    )
  "GUI bridge commands rejected in read-only buffers.")

;;;###autoload
(defun emacs-command-loop-gui-read-only-command-p (&optional command)
  "Return non-nil when COMMAND is in the GUI bridge registry.
When COMMAND is nil, use `emacs-command-loop-gui-command'."
  (let* ((command (or command emacs-command-loop-gui-command))
         (name (cond
                ((symbolp command) (symbol-name command))
                ((stringp command) command)
                (t nil))))
    (and name
         (member name emacs-command-loop-gui-read-only-command-names)
         t)))

(defconst emacs-command-loop-gui-prefix-command-names
  '(
    "universal-argument"
    "digit-argument"
    "negative-argument"
    )
  "GUI bridge prefix-argument commands.")

;;;###autoload
(defun emacs-command-loop-gui-prefix-command-p (&optional command)
  "Return non-nil when COMMAND is in the GUI bridge registry.
When COMMAND is nil, use `emacs-command-loop-gui-command'."
  (let* ((command (or command emacs-command-loop-gui-command))
         (name (cond
                ((symbolp command) (symbol-name command))
                ((stringp command) command)
                (t nil))))
    (and name
         (member name emacs-command-loop-gui-prefix-command-names)
         t)))

(defconst emacs-command-loop-gui-prefix-repeat-command-names
  '("forward-char"
    "backward-char"
    "next-line"
    "previous-line"
    "delete-char"
    "backward-delete-char"
    "delete-backward-char"
    "self-insert-command")
  "GUI bridge commands repeated COUNT times for numeric prefix args.")

;;;###autoload
(defun emacs-command-loop-gui-prefix-repeat-command-p (&optional command)
  "Return non-nil when COMMAND should repeat under a numeric prefix arg.
When COMMAND is nil, use `emacs-command-loop-gui-command'."
  (let* ((command (or command emacs-command-loop-gui-command))
         (name (cond
                ((symbolp command) (symbol-name command))
                ((stringp command) command)
                (t nil))))
    (and name
         (member name emacs-command-loop-gui-prefix-repeat-command-names)
         t)))

(defconst emacs-command-loop-gui-prefix-invert-command-alist
  '((forward-char . backward-char)
    (backward-char . forward-char)
    (next-line . previous-line)
    (previous-line . next-line)
    (delete-char . delete-backward-char)
    (delete-backward-char . delete-char)
    (backward-delete-char . delete-char))
  "GUI bridge command mapping used for negative numeric prefix args.")

;;;###autoload
(defun emacs-command-loop-gui-prefix-inverted-command (&optional command)
  "Return COMMAND's negative-prefix inverse, or nil.
When COMMAND is nil, use `emacs-command-loop-gui-command'.  String
commands are accepted and interned for lookup."
  (let ((command (or command emacs-command-loop-gui-command)))
    (cdr (assq (cond
                ((symbolp command) command)
                ((stringp command) (intern command))
                (t nil))
               emacs-command-loop-gui-prefix-invert-command-alist))))

;;;###autoload
(defun emacs-command-loop-gui-prefix-arg-number (&optional text)
  "Return numeric value of GUI bridge textual prefix arg TEXT.
TEXT defaults to `emacs-command-loop-gui-prefix-arg'.  Empty text is 1;
a bare minus sign is -1."
  (let* ((text (or text emacs-command-loop-gui-prefix-arg ""))
         (index 0)
         (value 0)
         (negative nil)
         (seen-digit nil))
    (when (and (> (length text) 0)
               (= (aref text 0) ?-))
      (setq negative t)
      (setq index 1))
    (while (< index (length text))
      (let ((ch (aref text index)))
        (when (and (>= ch ?0) (<= ch ?9))
          (setq seen-digit t)
          (setq value (+ (* value 10) (- ch ?0)))))
      (setq index (1+ index)))
    (cond
     (seen-digit (if negative (- value) value))
     (negative -1)
     (t 1))))

;;;###autoload
(defun emacs-command-loop-gui-prefix-arg-absolute-number (&optional text)
  "Return absolute numeric value of GUI bridge textual prefix arg TEXT."
  (let ((value (emacs-command-loop-gui-prefix-arg-number text)))
    (if (< value 0) (- value) value)))

;;;###autoload
(defun emacs-command-loop-gui-prefix-number-string (value)
  "Return decimal string representation of prefix VALUE."
  (number-to-string value))

;;;###autoload
(defun emacs-command-loop-gui-prefix-digit-key (&optional arg keys)
  "Return prefix digit from ARG or KEYS, or the empty string.
ARG defaults to `emacs-command-loop-gui-arg'.  KEYS defaults to
`emacs-command-loop-gui-keys'.  The bridge command path stores the
typed digit either as an argument char or as the final key name char."
  (let ((arg (or arg emacs-command-loop-gui-arg ""))
        (keys (or keys emacs-command-loop-gui-keys ""))
        (digit ""))
    (when (> (length arg) 0)
      (let ((ch (aref arg 0)))
        (when (and (>= ch ?0) (<= ch ?9))
          (setq digit (substring arg 0 1)))))
    (when (and (equal digit "")
               (> (length keys) 0))
      (let ((ch (aref keys (1- (length keys)))))
        (when (and (>= ch ?0) (<= ch ?9))
          (setq digit (substring keys (1- (length keys)))))))
    digit))

;;;###autoload
(defun emacs-command-loop-gui-digit-argument ()
  "Append the active GUI digit-argument key to textual prefix state."
  (let ((digit (emacs-command-loop-gui-prefix-digit-key)))
    (unless (equal digit "")
      (emacs-command-loop-gui--set-prefix-arg
       (concat emacs-command-loop-gui-prefix-arg digit)))
    (emacs-command-loop-gui--set-status "prefix-arg")
    emacs-command-loop-gui-prefix-arg))

;;;###autoload
(defun emacs-command-loop-gui-negative-argument ()
  "Toggle a leading minus sign in GUI textual prefix state."
  (if (and (> (length emacs-command-loop-gui-prefix-arg) 0)
           (= (aref emacs-command-loop-gui-prefix-arg 0) ?-))
      (emacs-command-loop-gui--set-prefix-arg
       (substring emacs-command-loop-gui-prefix-arg 1))
    (emacs-command-loop-gui--set-prefix-arg
     (concat "-" emacs-command-loop-gui-prefix-arg)))
  (emacs-command-loop-gui--set-status "prefix-arg")
  emacs-command-loop-gui-prefix-arg)

;;;###autoload
(defun emacs-command-loop-gui-universal-argument ()
  "Update GUI textual prefix state for `universal-argument'."
  (if (equal emacs-command-loop-gui-prefix-arg "")
      (emacs-command-loop-gui--set-prefix-arg "4")
    (emacs-command-loop-gui--set-prefix-arg
     (emacs-command-loop-gui-prefix-number-string
      (* (emacs-command-loop-gui-prefix-arg-number) 4))))
  (emacs-command-loop-gui--set-status "prefix-arg")
  emacs-command-loop-gui-prefix-arg)

;;;###autoload
(defun emacs-command-loop-gui-invert-prefix-command-if-needed ()
  "Invert the active GUI command when the textual prefix arg is negative.
Return non-nil when the command was changed."
  (when (< (emacs-command-loop-gui-prefix-arg-number) 0)
    (let ((inverted
           (emacs-command-loop-gui-prefix-inverted-command
            emacs-command-loop-gui-command)))
      (when inverted
        (emacs-command-loop-gui--set-command inverted)
        (emacs-command-loop-gui--set-effective-command
         (symbol-name inverted))
        t))))

;;;###autoload
(defun emacs-command-loop-gui-execute-with-prefix-arg ()
  "Execute the active GUI command using textual prefix-arg semantics.
Numeric prefix args repeat simple motion/editing commands; negative
numeric prefix args first invert commands listed in
`emacs-command-loop-gui-prefix-invert-command-alist'."
  (let ((count (emacs-command-loop-gui-prefix-arg-absolute-number)))
    (emacs-command-loop-gui-invert-prefix-command-if-needed)
    (if (emacs-command-loop-gui-prefix-repeat-command-p
         emacs-command-loop-gui-command)
        (while (> count 0)
          (emacs-command-loop-gui-call-interactively
           emacs-command-loop-gui-command)
          (setq count (1- count)))
      (emacs-command-loop-gui-call-interactively
       emacs-command-loop-gui-command))
    (emacs-command-loop-gui--set-prefix-arg "")
    nil))

(defconst emacs-command-loop-gui-adapted-command-alist
  '((goto-char . goto-char)
    (zap-to-char . zap-to-char))
  "GUI bridge commands that require a transport-aware call adapter.
The car is the Emacs command, the cdr is the adapter kind supplied by
the GUI bridge backend.")

;;;###autoload
(defun emacs-command-loop-gui-command-adapter-kind (&optional command)
  "Return the GUI call adapter kind for COMMAND, or nil.
When COMMAND is nil, use `emacs-command-loop-gui-command'."
  (let ((command (or command emacs-command-loop-gui-command)))
    (cdr (assq (cond
                ((symbolp command) command)
                ((stringp command) (intern command))
                (t nil))
               emacs-command-loop-gui-adapted-command-alist))))

(defun emacs-command-loop-gui--call-adapted-command (command)
  "Call COMMAND through a registered GUI adapter, if one is needed."
  (let ((kind (emacs-command-loop-gui-command-adapter-kind command)))
    (when kind
      (emacs-command-loop-gui--backend-call :call-adapted-command
                                            command kind))))

;;;; --- M-x (execute-extended-command, Phase B.5) ----------------------

(defun emacs-command-loop-execute-extended-command
    (prefix-arg-incoming &optional command-name _typed)
  "Phase B.5 MVP: read a command name and dispatch it.

PREFIX-ARG-INCOMING (= the M-x command's own prefix arg) is
restored into `emacs-command-loop--prefix-arg' before the inner
`call-interactively' so the dispatched command sees it.
COMMAND-NAME may be supplied directly (= for tests / scripted
calls) to skip the minibuffer reader."
  (let* ((cmd-name
          (or command-name
              (cond
               ((fboundp 'emacs-minibuffer-completing-read)
                (emacs-minibuffer-completing-read
                 "M-x " obarray 'commandp t nil
                 'extended-command-history))
               ((fboundp 'completing-read)
                (completing-read "M-x " obarray 'commandp t nil
                                 'extended-command-history))
               (t (signal 'emacs-command-loop-error
                          (list 'no-completing-read))))))
         (cmd (cond
               ((symbolp cmd-name) cmd-name)
               ((stringp cmd-name) (intern cmd-name))
               (t (signal 'wrong-type-argument
                          (list 'string-or-symbol cmd-name))))))
    (let ((emacs-command-loop--prefix-arg prefix-arg-incoming))
      (emacs-command-loop-call-interactively cmd))))

;;;; --- frontend key dispatch (Task #17, M3) --------------------------

;;;###autoload
(defun emacs-command-loop-dispatch-key (key)
  "Look up KEY in the active keymap chain and run it if it is a command.

KEY is a single input event (a character or an event symbol such as
`tab').  Returns the command that ran when KEY resolves, through
`emacs-keymap-key-binding' (= the current buffer's local map, minor-mode
maps, and the global map, in that priority order), to a bound
interactive command; returns nil without any side effect when KEY has
no binding, or when the binding is a prefix keymap (this MVP only
dispatches single-event bindings; a caller wanting full prefix-key
sequences should use `emacs-command-loop-step' instead) or a
non-interactive function.

This is the shared \"dispatch or let the caller fall back\" primitive a
frontend uses so a buffer's real keymap (installed via `use-local-map'
when its major mode is set up, e.g. Magit's `magit-section-mode-map')
can override a frontend's fixed key table without that frontend
re-implementing keymap walking (Doc 33/AGENTS.md: keymap lookup +
`call-interactively' stay in this shared command-loop/keymap layer, not
in app/session glue)."
  (let ((binding (emacs-command-loop--lookup-command (vector key))))
    (cond
     ((null binding) nil)
     ((or (and (fboundp 'emacs-keymap-keymapp) (emacs-keymap-keymapp binding))
          (and (fboundp 'keymapp) (keymapp binding)))
      nil)
     ((commandp binding t)
      (emacs-command-loop-call-interactively binding)
      binding)
     (t nil))))

;; Keep the input specifications used by explicit substrate dispatch.
;; Only the public command names have interactive declarations.
(setq emacs-command-loop--substrate-commands
      (mapcar (lambda (entry)
                (let ((name (car entry)))
                  (list name (symbol-function name) (cons 'interactive (cdr entry)))))
              '((emacs-command-loop-keyboard-quit)
                (emacs-command-loop-recursive-edit)
                (emacs-command-loop-exit-recursive-edit)
                (emacs-command-loop-abort-recursive-edit)
                (emacs-command-loop-top-level)
                (emacs-command-loop-universal-argument)
                (emacs-command-loop-digit-argument "P")
                (emacs-command-loop-negative-argument "P")
                (emacs-command-loop-execute-extended-command "P"))))

(provide 'emacs-command-loop)

;;; emacs-command-loop.el ends here
