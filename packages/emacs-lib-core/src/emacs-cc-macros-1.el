;;; emacs-cc-macros-1.el --- Keyboard macro C primitive compatibility -*- lexical-binding: t; -*-

(defvar emacs-cc-macros-1--recording nil)
(defvar emacs-cc-macros-1--events nil)
(defvar last-kbd-macro nil)
(defvar defining-kbd-macro nil)
(defvar executing-kbd-macro nil)
(defvar auto-composition-mode t)
(defvar disable-point-adjustment nil)
(defvar global-disable-point-adjustment nil)
(defvar emacs-command-loop--undo-point)
(defvar emacs-command-loop--dispatching-p)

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

(defun emacs-cc-macros-1--execute-events (macro)
  "Dispatch MACRO through the shared key reader and command primitives."
  (let ((unread-command-events (append macro nil))
        (prefix-arg nil)
        (emacs-command-loop--dispatching-p t))
    (setq last-command nil real-last-command nil)
    (set-buffer (window-buffer (selected-window)))
    (while unread-command-events
      (set-buffer (window-buffer (selected-window)))
      ;; GNU command_loop_1 clears the recorded keys before each command;
      ;; without this `this-single-command-keys' (read by isearch's
      ;; pre-command hook) accumulates every key of the macro.
      (when (fboundp 'clear-this-command-keys) (clear-this-command-keys t))
      (let* ((read (emacs-command-loop--read-keys-vec nil t))
             (keys (car read))
             (command (cdr read))
             (buffer (current-buffer))
             (previous-point (point))
             (emacs-command-loop--undo-point (cons buffer previous-point)))
        ;; The headless bootstrap has an empty global map until editor
        ;; initialization.  Supply its usual printable-character binding
        ;; without mutating that map; explicit bindings still win.
        (when (and (null command) (= (length keys) 1)
                   (characterp (aref keys 0)) (>= (aref keys 0) 32)
                   (/= (aref keys 0) 127))
          (setq command 'self-insert-command))
        (setq this-command command real-this-command command
              last-command-event (aref keys (1- (length keys)))
              disable-point-adjustment nil)
        ;; GNU batch startup does not install the tooltip pre-hook.
        ;; The shared image starts both batch and graphical sessions and
        ;; can load either the bridge or the vendor's tooltip definition.
        (when pre-command-hook
          (if noninteractive
              (unless (equal pre-command-hook '(tooltip-hide))
                (run-hook-wrapped 'pre-command-hook
                                  (lambda (hook)
                                    (unless (eq hook 'tooltip-hide)
                                      (funcall hook))
                                    nil)))
            (run-hooks 'pre-command-hook)))
        (when this-command (command-execute this-command))
        (run-hooks 'post-command-hook)
        (setq last-command this-command
              real-last-command real-this-command)
        (emacs-cc-macros-1--finish-command buffer previous-point)))
    (setq this-command nil real-this-command nil)
    (clear-this-command-keys t)))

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
            (executing-kbd-macro macro))
        (while (and (or (= n 0) (< i n))
                    (or (null loopfunc) (funcall loopfunc)))
          (emacs-cc-macros-1--execute-events macro)
          (setq i (1+ i))))
      nil)))

(unless (fboundp 'start-kbd-macro)
  (defun start-kbd-macro (append &optional no-exec)
    "Record subsequent keyboard input, defining a keyboard macro."
    (when emacs-cc-macros-1--recording (error "Already defining kbd macro"))
    (setq emacs-cc-macros-1--recording t
          defining-kbd-macro t
          emacs-cc-macros-1--events (if append (append last-kbd-macro nil) nil))
    (message (if append "Appending to kbd macro..." "Defining kbd macro..."))
    t))

(unless (fboundp 'store-kbd-macro-event)
  (defun store-kbd-macro-event (event)
    "Store EVENT into the keyboard macro being defined."
    (when emacs-cc-macros-1--recording
      (setq emacs-cc-macros-1--events (append emacs-cc-macros-1--events (list event))))
    nil))

(unless (fboundp 'cancel-kbd-macro-events)
  (defun cancel-kbd-macro-events ()
    "Cancel the events added to a keyboard macro for this command."
    (setq emacs-cc-macros-1--events nil)
    nil))

(unless (fboundp 'end-kbd-macro)
  (defun end-kbd-macro (&optional repeat loopfunc)
    "Finish defining a keyboard macro."
    (unless emacs-cc-macros-1--recording (error "Not defining kbd macro"))
    (setq emacs-cc-macros-1--recording nil defining-kbd-macro nil)
    (message "Keyboard macro defined")
    (if (and repeat (> repeat 1))
        (execute-kbd-macro last-kbd-macro (1- repeat) loopfunc)
      nil)))

(unless (fboundp 'call-last-kbd-macro)
  (defun call-last-kbd-macro (&optional prefix loopfunc)
    "Call the last keyboard macro that you defined with `start-kbd-macro'."
    (unless (and (boundp 'last-kbd-macro) last-kbd-macro)
      (error "No kbd macro has been defined"))
    (execute-kbd-macro last-kbd-macro (or prefix 1) loopfunc)))

(provide 'emacs-cc-macros-1)
