;;; emacs-cc-macros-1.el --- Keyboard macro C primitive compatibility -*- lexical-binding: t; -*-

(defvar emacs-cc-macros-1--events nil)
(defvar last-kbd-macro nil)
(defvar defining-kbd-macro nil)
(defvar executing-kbd-macro nil)
(defvar executing-kbd-macro-index)
(defvar real-this-command)
(defvar real-last-command)
(defvar auto-composition-mode t)
(defvar disable-point-adjustment nil)
(defvar global-disable-point-adjustment nil)
(defvar emacs-command-loop--undo-point)
(defvar emacs-command-loop--unread-events)
(defvar emacs-command-loop--last-read-position)
(defvar emacs-command-loop--sequence-command)
(defvar emacs-command-loop-builtins--key-vector-reader nil)
(defvar emacs-command-loop-builtins--macro-key-reader nil)
(defvar emacs-keymap-mutation-epoch)
(defvar unread-post-input-method-events)
(defvar input-decode-map)
(defvar function-key-map)
(defvar key-translation-map)

(defun emacs-cc-macros-1--finish-command (buffer previous-point)
  "Perform the automatic-composition line scan after a macro command.
GNU command_loop_1 checks composition at the previous point after an edit.
The check scans back to the line beginning even when no composition exists;
this lazily creates the buffer's newline cache.  Keep point unchanged."
  (when (and (eq buffer (current-buffer))
             (eq buffer (window-buffer (selected-window)))
             (/= previous-point (point))
             enable-multibyte-characters auto-composition-mode)
    (let ((position (cond ((and (not disable-point-adjustment)
                                (not global-disable-point-adjustment)
                                (> previous-point (point-min))
                                (< previous-point (point-max)))
                           previous-point)
                          ((and (> (point) (point-min))
                                (< (point) (point-max)))
                           (point)))))
      (when (and position (not (get-text-property position 'composition)))
        (save-excursion
          (goto-char position)
          (line-beginning-position))))))

(defun emacs-cc-macros-1--key-context ()
  "Return the current lookup inputs, compared by identity during playback."
  ;; Active modes and position-specific maps can change without a map
  ;; write.  Translations can be rebound, and function cells participate
  ;; in lookup through symbolic prefix maps.
  (nconc (list (current-buffer) emacs-keymap-mutation-epoch
               (nelisp--function-epoch) input-decode-map function-key-map
               key-translation-map)
         (emacs-keymap-chain-at)))

(defun emacs-cc-macros-1--same-context-p (current saved)
  "Return non-nil if CURRENT and SAVED have identical lookup inputs."
  (while (and current saved (eq (car current) (car saved)))
    (setq current (cdr current) saved (cdr saved)))
  (and (null current) (null saved)))

(defun emacs-cc-macros-1--before-only-reader-p (function)
  "Whether FUNCTION runs only before advice around the installed reader."
  (while (and (fboundp 'advice--p) (advice--p function)
              (eq (advice--how function) :before))
    (setq function (advice--cdr function)))
  (eq function emacs-command-loop-builtins--key-vector-reader))

(defun emacs-cc-macros-1--plain-event-bindings-p (event maps)
  "Whether EVENT has only plain definitions in MAPS.
Check the raw bindings once before caching.  A menu filter can return a
different command without changing the map.  Leave symbolic maps to the
ordinary reader, which may load them while resolving the binding."
  (catch 'complex-binding
    (let (seen)
      (while maps
        (let ((map (pop maps)))
          (unless (or (null map) (memq map seen))
            (unless (and (eq (car-safe map) 'keymap) (proper-list-p (cdr map)))
              (throw 'complex-binding nil))
            (push map seen)
            (dolist (entry (cdr map))
              (let* ((head (car-safe entry))
                     (binding
                      (cond
                       ((eq head 'keymap) (push entry maps) nil)
                       ((eq head :emacs-keymap-parent) (push (cdr entry) maps) nil)
                       ((and (symbolp entry) entry (not (eq entry 'keymap)))
                        (throw 'complex-binding nil))
                       ((eq head event) (cdr entry))
                       ((emacs-char-table-p entry) (emacs-char-table-ref entry event))
                       ((and (eq head t) (vectorp (cdr entry)))
                        (let ((keys (cdr entry)))
                          (and (< event (length keys)) (aref keys event))))
                       ((and (vectorp entry) (< event (length entry)))
                        (aref entry event)))))
                (when (consp binding) (throw 'complex-binding nil)))))))
      t)))

(defvar executing-kbd-macro-index)

(defun emacs-cc-macros-1--safe-remove-hook-function (hook function defaultp)
  (let* ((value (if defaultp (default-value hook) (symbol-value hook)))
         (new-value (if (eq value function)
                        nil
                      (delq function (copy-sequence value)))))
    (if defaultp
        (set-default hook new-value)
      (set hook new-value))))

(defun emacs-cc-macros-1--safe-hook-failed (hook function defaultp error-data)
  "Report ERROR-DATA of FUNCTION on HOOK and take FUNCTION off it, as keyboard.c does."
  (message "Error in %s (%S): %S" hook function error-data)
  (emacs-cc-macros-1--safe-remove-hook-function
   hook function (or defaultp (not (local-variable-p hook)))))

(defun emacs-cc-macros-1--run-safe-hooks (hook)
  "Run the functions of HOOK; one that signals an error is taken off the hook.
Runs twice for every key, so an ordinary function costs one handler and one
call.  IN-DEFAULT is non-nil inside the default value, which t stands for."
  (let ((functions (symbol-value hook)) (in-default nil) (rest nil) (function nil))
    (when functions
      (unless (nelisp--hook-list-p functions) (setq functions (list functions)))
      (while functions
        (setq function (car functions) functions (cdr functions))
        (if (eq function t)
            (unless in-default
              (setq rest functions in-default t functions (default-value hook))
              (when (and functions (not (nelisp--hook-list-p functions)))
                (setq functions (list functions))))
          (condition-case error-data
              (funcall function)
            (error (emacs-cc-macros-1--safe-hook-failed
                    hook function in-default error-data))))
        (when (and in-default (null functions))
          (setq functions rest rest nil in-default nil)))))
  nil)

(defun emacs-cc-macros-1--execute-events (macro)
  "Dispatch MACRO through the shared key reader and command primitives."
  (let* ((executing-kbd-macro-index 0)
         (prefix-arg nil)
         (bindings (make-vector 95 nil))
         saved-context read-keys read-event read-binding reader-function before-only
         (reader
          (when (fboundp 'nelisp--function-epoch)
            (lambda (continue)
              (setq read-event nil read-binding nil)
              (let ((event (cond
                            (unread-command-events (car unread-command-events))
                            ((emacs-command-loop--macro-pending-p)
                             (aref executing-kbd-macro
                                   executing-kbd-macro-index)))))
                (when (and (integerp event) (<= 32 event 126)
                           (not unread-post-input-method-events)
                           (not emacs-command-loop--unread-events))
                  (let ((context (emacs-cc-macros-1--key-context)))
                    (unless (emacs-cc-macros-1--same-context-p context saved-context)
                      (setq bindings (make-vector 95 nil))
                      (setq saved-context context)))
                  (setq read-event event read-binding (aref bindings (- event 32)))))
              (setq read-keys
                    (if read-binding
                        (progn
                          (unless continue (emacs-command-loop-clear-this-command-keys))
                          (setq emacs-command-loop--last-read-position nil)
                          ;; Preserve the shared reader's event consumption,
                          ;; quit handling and timer bookkeeping.
                          (let ((event (emacs-command-loop-read-event)))
                            (emacs-command-loop-record-key event)
                            (vector event)))
                      (emacs-command-loop-read-key-sequence-vector nil continue)))))))
    (set-buffer (window-buffer (selected-window)))
    ;; keyboard.c command_loop_1 starts a loop of its own for every
    ;; iteration: the hook runs for the command that started it.
    (setq deactivate-mark nil)
    (when (boundp 'last-prefix-arg) (setq last-prefix-arg nil))
    (when (fboundp 'clear-this-command-keys) (clear-this-command-keys t))
    (when (bound-and-true-p post-command-hook)
      (with-demoted-errors "Error in post-command-hook: %S"
        (run-hooks 'post-command-hook)))
    (setq last-command this-command
          real-last-command real-this-command)
    (unless (consp last-command-event)
      (setq last-repeatable-command real-this-command))
    (while (or unread-command-events (emacs-command-loop--macro-pending-p))
      (let ((buffer (window-buffer (selected-window))))
        (unless (eq buffer (current-buffer)) (set-buffer buffer)))
      ;; Clear recorded keys before the reader's advice and command hooks.
      (when (fboundp 'clear-this-command-keys) (clear-this-command-keys t))
      (setq read-keys nil read-event nil read-binding nil
            this-command nil real-this-command nil)
      (let* ((function (indirect-function 'read-key-sequence-vector))
             (before-only
              (if (eq function reader-function) before-only
                (setq reader-function function
                      before-only (emacs-cc-macros-1--before-only-reader-p function))))
             (keys (let ((emacs-command-loop-builtins--macro-key-reader reader))
                     (read-key-sequence-vector nil)))
             (event (aref keys (1- (length keys))))
             ;; Advice can change the result or the lookup context after
             ;; the reader returns.  Keep the final lookup in those cases.
             (cacheable
              (and read-event (eq keys read-keys) (= (length keys) 1) (eq event read-event)
                   (not unread-post-input-method-events)
                   (not emacs-command-loop--unread-events)
                   (eq (indirect-function 'key-binding)
                       (symbol-function 'emacs-keymap-builtins--key-binding))
                   (or before-only
                       (emacs-cc-macros-1--same-context-p
                        (emacs-cc-macros-1--key-context) saved-context))))
             (cached (and cacheable read-binding))
             (command (or cached (key-binding keys)))
             (buffer (current-buffer))
             (previous-point (point))
             (emacs-command-loop--undo-point (cons buffer previous-point)))
        (when (and cacheable (not cached) command (symbolp command)
                   (emacs-cc-macros-1--plain-event-bindings-p
                    event (nthcdr 6 saved-context)))
          (aset bindings (- event 32) command))
        ;; The headless bootstrap has an empty global map until editor
        ;; initialization.  Supply its usual printable-character binding
        ;; without mutating that map; explicit bindings still win.
        (when (and (null command) (= (length keys) 1)
                   (characterp event) (>= event 32) (/= event 127))
          (setq command 'self-insert-command))
        (setq this-command command real-this-command command
              last-command-event event
              disable-point-adjustment nil)
        (emacs-cc-macros-1--run-safe-hooks 'pre-command-hook)
        ;; keyboard.c command_loop_1: the undo boundary of the previous
        ;; command before this one, and what `repeat' repeats after it.
        (when (fboundp 'emacs-command-loop--undo-before-command)
          (emacs-command-loop--undo-before-command))
        ;; keyboard.c command_loop_1 calls `undefined' for an unbound key.
        (cond (this-command (command-execute this-command))
              ((fboundp 'undefined) (funcall 'undefined)))
        (emacs-cc-macros-1--run-safe-hooks 'post-command-hook)
        (when (boundp 'last-prefix-arg)
          (setq last-prefix-arg current-prefix-arg))
        (setq last-command this-command
              real-last-command real-this-command)
        (unless (consp last-command-event)
          (setq last-repeatable-command real-this-command))
        (emacs-cc-macros-1--finish-command buffer previous-point)))
    ;; keyboard.c: reading past the end of a macro starts a new, empty key
    ;; sequence.
    (setq this-command nil real-this-command nil)
    (when (fboundp 'clear-this-command-keys) (clear-this-command-keys t))))

(unless (fboundp 'execute-kbd-macro)
  (defun execute-kbd-macro (macro &optional count loopfunc)
    "Execute MACRO as a sequence of events.
If MACRO is a symbol, follow its function definition until a string or vector is found.
COUNT is a repeat count, or nil for once, or 0 for infinite loop.
LOOPFUNC, when non-nil, is called before each iteration; nil stops execution.
The selected-window buffer is made current before execution."
    (let ((seen nil))
      (while (and (symbolp macro) macro)
        (when (memq macro seen) (setq macro nil))
        (push macro seen)
        (setq macro (and macro (symbol-function macro))))
      (unless (or (stringp macro) (vectorp macro))
        (error "Keyboard macros must be strings or vectors"))
      (let ((n (or count 1)) (i 0)
            (real real-this-command))
        (unwind-protect
            (let ((executing-kbd-macro macro)
                  (executing-kbd-macro-index 0))
              (while (and (or (= n 0) (< i n))
                          (progn (setq executing-kbd-macro-index 0
                                       prefix-arg nil)
                                 (or (null loopfunc) (funcall loopfunc))))
                (emacs-cc-macros-1--execute-events macro)
                (setq i (1+ i))))
          (setq real-this-command real)
          (run-hooks 'kbd-macro-termination-hook))
        (when (> i 0) (setq this-command nil)))
      nil)))

(unless (fboundp 'start-kbd-macro)
  (defun start-kbd-macro (append &optional no-exec)
    "Record subsequent keyboard input, defining a keyboard macro.
With APPEND non-nil add to `last-kbd-macro', replaying it first unless
NO-EXEC is non-nil."
    (when defining-kbd-macro (error "Already defining kbd macro"))
    (when append
      (unless (or (stringp last-kbd-macro) (vectorp last-kbd-macro))
        (signal 'wrong-type-argument (list 'arrayp last-kbd-macro)))
      (unless no-exec (execute-kbd-macro last-kbd-macro)))
    (setq defining-kbd-macro t
          emacs-cc-macros-1--events (if append (append last-kbd-macro nil) nil))
    (message (if append "Appending to kbd macro..." "Defining kbd macro..."))
    t))

(unless (fboundp 'store-kbd-macro-event)
  (defun store-kbd-macro-event (event)
    "Store EVENT into the keyboard macro being defined."
    (when defining-kbd-macro
      (setq emacs-cc-macros-1--events (append emacs-cc-macros-1--events (list event))))
    nil))

(unless (fboundp 'cancel-kbd-macro-events)
  (defun cancel-kbd-macro-events ()
    "Cancel the events added to a keyboard macro for this command."
    (setq emacs-cc-macros-1--events nil)
    nil))

(unless (fboundp 'end-kbd-macro)
  (defun end-kbd-macro (&optional repeat loopfunc)
    "Finish defining a keyboard macro.
`last-kbd-macro' becomes the events recorded so far, without those of the
command ending the definition."
    (unless defining-kbd-macro (error "Not defining kbd macro"))
    (setq defining-kbd-macro nil)
    (let* ((events emacs-cc-macros-1--events)
           (keys (and (fboundp 'this-command-keys-vector)
                      (append (this-command-keys-vector) nil)))
           (keep (- (length events) (length keys))))
      (when (and keys (>= keep 0) (equal (nthcdr keep events) keys))
        (setq events (butlast events (length keys))))
      (setq last-kbd-macro (vconcat events)))
    (message "Keyboard macro defined")
    (cond ((null repeat) nil)
          ((= repeat 0) (execute-kbd-macro last-kbd-macro 0 loopfunc))
          ((> repeat 1) (execute-kbd-macro last-kbd-macro (1- repeat) loopfunc)))))

(unless (fboundp 'call-last-kbd-macro)
  (defun call-last-kbd-macro (&optional prefix loopfunc)
    "Call the last keyboard macro that you defined with `start-kbd-macro'."
    (unless (and (boundp 'last-kbd-macro) last-kbd-macro)
      (error "No kbd macro has been defined"))
    (execute-kbd-macro last-kbd-macro (or prefix 1) loopfunc)))

(provide 'emacs-cc-macros-1)
