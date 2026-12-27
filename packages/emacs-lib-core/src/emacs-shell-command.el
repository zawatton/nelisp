;;; emacs-shell-command.el --- Interactive shell-command layer  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 zawatton + Claude

;; This file is part of nelisp-emacs.

;;; Commentary:

;; Interactive shell-command UI for docs/design/02-v01-daily-driver.org
;; §3.4.1 (M4.1).  This layer intentionally stays thin:
;;
;; - sync commands dispatch through the existing process substrate's
;;   `call-process' / `call-process-region';
;; - async commands dispatch through `make-process';
;; - the module owns only the UI-level buffer selection, replacement,
;;   status messaging, and key installation for M-! / M-| / M-&.

;;; Code:

(require 'cl-lib)
(require 'emacs-process-builtins)

(defgroup emacs-shell-command nil
  "Interactive shell-command helpers."
  :group 'processes)

(defconst emacs-shell-command-output-buffer-name "*Shell Output*"
  "Default output buffer for synchronous shell commands.")

(defconst emacs-shell-command-async-buffer-name "*Async Shell Command*"
  "Default output buffer for asynchronous shell commands.")

(defvar emacs-shell-command-shell-file-name
  (emacs-process-resolve-shell-file-name)
  "Shell program used by the GUI bridge shell-command helpers.")

(defvar emacs-shell-command-last-async-process nil
  "Most recent process started by `async-shell-command'.")

;;;; GUI bridge adapter -------------------------------------------------

(defvar emacs-shell-command-gui-backend nil
  "PLIST of GUI bridge shell/project backend callbacks.
The runtime owns shell/project command semantics; the backend owns
transport files and bridge buffer state.")

;;;###autoload
(defun emacs-shell-command-gui-register-backend (&rest backend)
  "Register BACKEND plist for GUI shell/project command helpers."
  (setq emacs-shell-command-gui-backend backend))

(defun emacs-shell-command-gui--backend-call (key &rest args)
  "Call GUI shell backend function KEY with ARGS when registered."
  (let ((fn (and emacs-shell-command-gui-backend
                 (plist-get emacs-shell-command-gui-backend key))))
    (when fn
      (apply fn args))))

(defun emacs-shell-command-gui--arg ()
  "Return current GUI bridge shell command argument."
  (or (emacs-shell-command-gui--backend-call :arg) ""))

(defun emacs-shell-command-gui--set-arg (arg)
  "Set current GUI bridge shell command ARG."
  (emacs-shell-command-gui--backend-call :set-arg arg))

(defun emacs-shell-command-gui--set-status (status)
  "Set GUI bridge STATUS."
  (emacs-shell-command-gui--backend-call :set-status status))

(defun emacs-shell-command-gui--transport-path (name)
  "Return bridge transport path NAME."
  (or (emacs-shell-command-gui--backend-call :transport-path name) ""))

(defun emacs-shell-command-gui--write-file (path text)
  "Write TEXT to PATH through the GUI backend."
  (emacs-shell-command-gui--backend-call :write-file path text))

(defun emacs-shell-command-gui--read-file (path)
  "Read PATH through the GUI backend."
  (or (emacs-shell-command-gui--backend-call :read-file path) ""))

(defun emacs-shell-command-gui--save-current-buffer-state ()
  "Ask the GUI backend to persist current buffer state."
  (emacs-shell-command-gui--backend-call :save-current-buffer-state))

(defun emacs-shell-command-gui--select-buffer (name read-only)
  "Ask GUI backend to select buffer NAME with READ-ONLY flag."
  (emacs-shell-command-gui--backend-call :select-buffer name read-only))

(defun emacs-shell-command-gui--buffer-string ()
  "Return current GUI bridge buffer string."
  (or (emacs-shell-command-gui--backend-call :buffer-string) ""))

(defun emacs-shell-command-gui--set-buffer-string (text)
  "Set current GUI bridge buffer string to TEXT."
  (emacs-shell-command-gui--backend-call :set-buffer-string text))

(defun emacs-shell-command-gui--set-compilation-buffer-string (text)
  "Set GUI bridge compilation buffer string to TEXT."
  (emacs-shell-command-gui--backend-call
   :set-compilation-buffer-string text))

(defun emacs-shell-command-gui--show-compilation-buffer ()
  "Ask GUI backend to show the compilation buffer."
  (emacs-shell-command-gui--backend-call :show-compilation-buffer))

(defun emacs-shell-command-gui--project-command-directory ()
  "Return current GUI project command directory."
  (or (emacs-shell-command-gui--backend-call :project-command-directory)
      "."))

(defun emacs-shell-command-gui-shell-quote-argument (text)
  "Quote TEXT for POSIX shell use."
  (let ((index 0)
        (out "'")
        (text (or text "")))
    (while (< index (length text))
      (let ((ch (aref text index)))
        (if (= ch ?')
            (setq out (concat out "'\\''"))
          (setq out (concat out (substring text index (1+ index))))))
      (setq index (1+ index)))
    (concat out "'")))

(defun emacs-shell-command-gui-project-shell-command-text (&optional command)
  "Return shell COMMAND wrapped in a cd to the current project directory."
  (let ((directory (emacs-shell-command-gui--project-command-directory)))
    (concat "cd "
            (emacs-shell-command-gui-shell-quote-argument directory)
            " && "
            (or command (emacs-shell-command-gui--arg)))))

(defun emacs-shell-command-output-text (text &optional placeholder)
  "Return shell output TEXT, or PLACEHOLDER when TEXT is empty."
  (if (or (null text) (= 0 (length text)))
      (or placeholder "[shell-command: no output]\n")
    text))

(defun emacs-shell-command-run-to-string (command &optional input-text)
  "Run shell COMMAND and return stdout as a string.
When INPUT-TEXT is non-nil, feed it to COMMAND through a temporary stdin
file.  This is a display-backend neutral helper for small synchronous
command surfaces."
  (cond
   ((null input-text)
    (or (and (fboundp 'shell-command-to-string)
             (shell-command-to-string command))
        ""))
   (t
    (let* ((tmp (and (fboundp 'make-temp-file)
                     (make-temp-file "emacs-shell-command-stdin-")))
           (rendered nil))
      (cond
       ((null tmp)
        (or (and (fboundp 'shell-command-to-string)
                 (shell-command-to-string command))
            ""))
       (t
        (unwind-protect
            (progn
              (with-temp-buffer
                (insert input-text)
                (write-region (point-min) (point-max) tmp))
              (setq rendered
                    (or (and
                         (fboundp 'shell-command-to-string)
                         (shell-command-to-string
                          (format "%s < %s"
                                  command
                                  (if (fboundp 'shell-quote-argument)
                                      (shell-quote-argument tmp)
                                    (emacs-shell-command-gui-shell-quote-argument
                                     tmp)))))
                        "")))
          (when (and tmp (file-exists-p tmp))
            (delete-file tmp)))
        rendered))))))

(defun emacs-shell-command-lightweight-output (command-line)
  "Return lightweight visible output for COMMAND-LINE.
This preserves the TUI daily-driver fallback where `printf ARG' renders ARG
directly and other commands echo the command line plus a newline."
  (let ((prefix "printf "))
    (if (and (stringp command-line)
             (>= (length command-line) (length prefix))
             (equal (substring command-line 0 (length prefix)) prefix))
        (substring command-line (length prefix))
      (concat (or command-line "") "\n"))))

(defun emacs-shell-command-run-lightweight-command (&rest plist)
  "Run a lightweight frontend shell command.
PLIST accepts `:read-string', `:prompt', `:output-function',
`:emit-function', `:display-function', and `:buffer-name'.  This helper
owns the reusable read/render/display command shape while the frontend
keeps concrete prompt and display callbacks."
  (let* ((read-string (plist-get plist :read-string))
         (prompt (or (plist-get plist :prompt) "Shell command: "))
         (output-function (or (plist-get plist :output-function)
                              #'emacs-shell-command-lightweight-output))
         (emit-function (plist-get plist :emit-function))
         (display-function (plist-get plist :display-function))
         (buffer-name (or (plist-get plist :buffer-name)
                          emacs-shell-command-output-buffer-name))
         (command-line (and read-string (funcall read-string prompt))))
    (when (and command-line (> (length command-line) 0))
      (let ((text (funcall output-function command-line)))
        (when emit-function
          (funcall emit-function text))
        (if display-function
            (funcall display-function buffer-name text)
          text)))))

(defun emacs-shell-command-run-buffer-command (&rest plist)
  "Read, run, and display a synchronous shell command.
PLIST accepts `:read-string', `:prompt', `:run-function',
`:output-text-function', `:display-function', `:status-function',
`:message-function', and `:buffer-name'.  The frontend owns concrete
prompt/display callbacks; this helper owns empty input handling, command
execution, output normalization, status text, and error reporting."
  (let* ((read-string (plist-get plist :read-string))
         (prompt (or (plist-get plist :prompt) "Shell command: "))
         (run-function (or (plist-get plist :run-function)
                           #'emacs-shell-command-run-to-string))
         (output-text-function (or (plist-get plist :output-text-function)
                                   #'emacs-shell-command-output-text))
         (display-function (plist-get plist :display-function))
         (status-function (plist-get plist :status-function))
         (message-function (plist-get plist :message-function))
         (buffer-name (or (plist-get plist :buffer-name)
                          "*Shell Command Output*"))
         (command-line (and read-string (funcall read-string prompt))))
    (cond
     ((or (null command-line) (= 0 (length command-line)))
      (when status-function
        (funcall status-function "shell-command: empty"))
      nil)
     (t
      (condition-case err
          (let ((out (funcall run-function command-line)))
            (when display-function
              (funcall display-function
                       buffer-name
                       (funcall output-text-function out)))
            (when status-function
              (funcall status-function
                       (format "shell-command: %s (%d bytes)"
                               command-line
                               (length (or out "")))))
            out)
        (error
         (when message-function
           (funcall message-function
                    "shell-command: %s"
                    (cond
                     ((stringp (cadr err)) (cadr err))
                     (t (prin1-to-string err)))))
         nil))))))

(defun emacs-shell-command-run-region-buffer-command (&rest plist)
  "Read, run, and display a shell command fed by region text.
PLIST accepts `:region-bounds', `:region-text', `:read-string',
`:prompt', `:run-function', `:output-text-function', `:display-function',
`:status-function', `:message-function', and `:buffer-name'."
  (let* ((region-bounds (plist-get plist :region-bounds))
         (bounds (cond
                  ((functionp region-bounds) (funcall region-bounds))
                  (t region-bounds)))
         (status-function (plist-get plist :status-function)))
    (cond
     ((null bounds)
      (when status-function
        (funcall status-function "shell-command-on-region: no region"))
      nil)
     (t
      (let* ((read-string (plist-get plist :read-string))
             (prompt (or (plist-get plist :prompt)
                         "Shell command on region: "))
             (run-function (or (plist-get plist :run-function)
                               #'emacs-shell-command-run-to-string))
             (output-text-function
              (or (plist-get plist :output-text-function)
                  #'emacs-shell-command-output-text))
             (display-function (plist-get plist :display-function))
             (message-function (plist-get plist :message-function))
             (buffer-name (or (plist-get plist :buffer-name)
                              "*Shell Command Output*"))
             (command-line (and read-string (funcall read-string prompt))))
        (cond
         ((or (null command-line) (= 0 (length command-line)))
          (when status-function
            (funcall status-function "shell-command-on-region: empty"))
          nil)
         (t
          (condition-case err
              (let* ((region-text-function (plist-get plist :region-text))
                     (text (cond
                            ((functionp region-text-function)
                             (funcall region-text-function
                                      (car bounds)
                                      (cdr bounds)))
                            (t "")))
                     (out (funcall run-function command-line text)))
                (when display-function
                  (funcall display-function
                           buffer-name
                           (funcall output-text-function out)))
                (when status-function
                  (funcall status-function
                           (format "shell-command-on-region: %d→%d bytes"
                                   (length text)
                                   (length (or out "")))))
                out)
            (error
             (when message-function
               (funcall message-function
                        "shell-command-on-region: %s"
                        (cond
                         ((stringp (cadr err)) (cadr err))
                         (t (prin1-to-string err)))))
             nil)))))))))

(defun emacs-shell-command-gui--call-process-available-p ()
  "Return non-nil when a GUI bridge process substrate is available."
  (or (fboundp 'call-process)
      (and emacs-shell-command-gui-backend
           (plist-get emacs-shell-command-gui-backend :call-process))))

(defun emacs-shell-command-gui--call-process (&rest args)
  "Call the GUI bridge process substrate with ARGS."
  (let ((fn (and emacs-shell-command-gui-backend
                 (plist-get emacs-shell-command-gui-backend :call-process))))
    (if fn
        (apply fn args)
      (apply #'call-process args))))

(defun emacs-shell-command-gui--status-to-bridge (status)
  "Publish STATUS to the GUI bridge and return STATUS."
  (emacs-shell-command-gui--set-status
   (if (and (integerp status) (= status 0)) "ok" "error"))
  status)

(defun emacs-shell-command-gui-shell-command-core (command output-name
                                                         unavailable-text)
  "Run shell COMMAND into OUTPUT-NAME and current GUI output buffer.
UNAVAILABLE-TEXT is used when no process substrate is available."
  (let ((output-file
         (emacs-shell-command-gui--transport-path output-name))
        (status 1))
    (emacs-shell-command-gui--save-current-buffer-state)
    (emacs-shell-command-gui--write-file output-file "")
    (emacs-shell-command-gui--select-buffer "*Shell Command Output*" t)
    (if (and (emacs-shell-command-gui--call-process-available-p)
             (not (equal command "")))
        (setq status
              (emacs-shell-command-gui--call-process
               emacs-shell-command-shell-file-name nil nil nil "-c"
               (concat "exec > " output-file " 2>&1\n"
                       command)))
      (setq status 127))
    (if (equal command "")
        (emacs-shell-command-gui--set-buffer-string "")
      (if (emacs-shell-command-gui--call-process-available-p)
          (emacs-shell-command-gui--set-buffer-string
           (emacs-shell-command-gui--read-file output-file))
        (emacs-shell-command-gui--set-buffer-string unavailable-text)))
    (emacs-shell-command-gui--status-to-bridge status)
    (emacs-shell-command-gui--save-current-buffer-state)
    status))

;;;###autoload
(defun emacs-shell-command-gui-shell-command ()
  "Run `shell-command' through the GUI bridge backend."
  (emacs-shell-command-gui-shell-command-core
   (emacs-shell-command-gui--arg)
   "nemacs-shell-command-output"
   "shell-command unavailable: no call-process substrate\n"))

;;;###autoload
(defun emacs-shell-command-gui-project-shell-command ()
  "Run `project-shell-command' through the GUI bridge backend."
  (let ((original (emacs-shell-command-gui--arg))
        (directory (emacs-shell-command-gui--project-command-directory))
        (status 1))
    (unwind-protect
        (progn
          (emacs-shell-command-gui--set-arg
           (emacs-shell-command-gui-project-shell-command-text original))
          (setq status (emacs-shell-command-gui-shell-command))
          (emacs-shell-command-gui--set-buffer-string
           (concat "Project directory: "
                   directory
                   "\n"
                   (emacs-shell-command-gui--buffer-string)))
          (emacs-shell-command-gui--save-current-buffer-state)
          status)
      (emacs-shell-command-gui--set-arg original))))

;;;###autoload
(defun emacs-shell-command-gui-async-shell-command ()
  "Run `async-shell-command' through the GUI bridge backend."
  (let ((command (emacs-shell-command-gui--arg))
        (output-file
         (emacs-shell-command-gui--transport-path
          "nemacs-async-shell-command-output"))
        (status 1))
    (if (and (not (equal command ""))
             (emacs-shell-command-gui--backend-call
              :async-native-available-p))
        (or (emacs-shell-command-gui--backend-call
             :async-start-native command)
            0)
      (progn
        (emacs-shell-command-gui--save-current-buffer-state)
        (emacs-shell-command-gui--write-file output-file "")
        (emacs-shell-command-gui--select-buffer
         emacs-shell-command-async-buffer-name t)
        (if (and (emacs-shell-command-gui--call-process-available-p)
                 (not (equal command "")))
            (setq status
                  (emacs-shell-command-gui--call-process
                   emacs-shell-command-shell-file-name nil output-file nil "-c"
                   command))
          (setq status 127))
        (if (emacs-shell-command-gui--call-process-available-p)
            (emacs-shell-command-gui--set-buffer-string
             (emacs-shell-command-gui--read-file output-file))
          (emacs-shell-command-gui--set-buffer-string
           "async-shell-command unavailable: no call-process substrate\n"))
        (emacs-shell-command-gui--status-to-bridge status)
        (emacs-shell-command-gui--save-current-buffer-state)
        status))))

;;;###autoload
(defun emacs-shell-command-gui-project-async-shell-command ()
  "Run `project-async-shell-command' through the GUI bridge backend."
  (let ((original (emacs-shell-command-gui--arg))
        (directory (emacs-shell-command-gui--project-command-directory))
        (status 1))
    (unwind-protect
        (progn
          (emacs-shell-command-gui--set-arg
           (emacs-shell-command-gui-project-shell-command-text original))
          (setq status (emacs-shell-command-gui-async-shell-command))
          (emacs-shell-command-gui--set-buffer-string
           (concat "Project directory: "
                   directory
                   "\n"
                   (emacs-shell-command-gui--buffer-string)))
          (emacs-shell-command-gui--save-current-buffer-state)
          status)
      (emacs-shell-command-gui--set-arg original))))

;;;###autoload
(defun emacs-shell-command-gui-project-compile ()
  "Run `project-compile' through the GUI bridge backend."
  (let* ((command (emacs-shell-command-gui--arg))
         (directory (emacs-shell-command-gui--project-command-directory))
         (output-file
          (emacs-shell-command-gui--transport-path
           "nemacs-project-compile-output"))
         (status 1))
    (emacs-shell-command-gui--save-current-buffer-state)
    (emacs-shell-command-gui--write-file output-file "")
    (if (and (emacs-shell-command-gui--call-process-available-p)
             (not (equal command "")))
        (setq status
              (emacs-shell-command-gui--call-process
               emacs-shell-command-shell-file-name nil nil nil "-c"
               (concat "cd "
                       (emacs-shell-command-gui-shell-quote-argument
                        directory)
                       " && exec > "
                       output-file
                       " 2>&1\n"
                       command)))
      (setq status 127))
    (emacs-shell-command-gui--set-compilation-buffer-string
     (concat "Project directory: "
             directory
             "\n"
             "Compile command: "
             command
             "\n"
             "Exit status: "
             (number-to-string status)
             "\n\n"
             (if (emacs-shell-command-gui--call-process-available-p)
                 (emacs-shell-command-gui--read-file output-file)
               "project-compile unavailable: no call-process substrate\n")))
    (if (equal command "")
        (emacs-shell-command-gui--set-status "error")
      (emacs-shell-command-gui--set-status "ok"))
    (emacs-shell-command-gui--show-compilation-buffer)
    status))

;;;###autoload
(defun emacs-shell-command-gui-project-interactive-shell-buffer
    (name kind prompt)
  "Show project shell placeholder buffer NAME for KIND with PROMPT."
  (let ((directory (emacs-shell-command-gui--project-command-directory)))
    (emacs-shell-command-gui--save-current-buffer-state)
    (emacs-shell-command-gui--select-buffer name nil)
    (emacs-shell-command-gui--set-buffer-string
     (concat "Project directory: "
             directory
             "\n"
             kind
             " process is not attached yet; this buffer preserves the project shell target for the GUI bridge.\n\n"
             prompt))
    (emacs-shell-command-gui--backend-call
     :set-point (length (emacs-shell-command-gui--buffer-string)))
    (emacs-shell-command-gui--set-status "ok")
    (emacs-shell-command-gui--save-current-buffer-state)
    (emacs-shell-command-gui--backend-call :apply-display-prefix-same-window)
    name))

;; Snapshot the host runtime's `shell-command' before this module
;; installs its polyfill.  Host Emacs's C `shell-command-to-string'
;; calls `shell-command' internally with `t' as OUTPUT-BUFFER (=
;; "insert at point in current buffer"), which our polyfill cannot
;; honour without the C subr's buffer-narrowing setup.  Saving the
;; original lets us delegate transparently in that one shape.
(defvar emacs-shell-command--orig-shell-command
  (and (fboundp 'shell-command)
       (subrp (symbol-function 'shell-command))
       (symbol-function 'shell-command))
  "Original `shell-command' subr captured at load time, or nil.")

(defun emacs-shell-command--read-command (prompt)
  "Read a shell command with PROMPT."
  (if (fboundp 'read-shell-command)
      (read-shell-command prompt)
    (read-string prompt)))

(defun emacs-shell-command--buffer-name (buffer default-name)
  "Resolve BUFFER designator, defaulting to DEFAULT-NAME."
  (cond
   ((null buffer) default-name)
   ((bufferp buffer) (buffer-name buffer))
   ((stringp buffer) buffer)
   (t (signal 'wrong-type-argument (list '(or null bufferp stringp) buffer)))))

(defun emacs-shell-command--get-buffer (buffer default-name)
  "Return output buffer designated by BUFFER or DEFAULT-NAME."
  (get-buffer-create
   (emacs-shell-command--buffer-name buffer default-name)))

(defun emacs-shell-command--prepare-buffer (buffer erase-p)
  "Prepare BUFFER for command output.
When ERASE-P is non-nil, erase first.  Return BUFFER."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (when erase-p
        (erase-buffer))
      (goto-char (point-max))))
  buffer)

(defun emacs-shell-command--message (fmt &rest args)
  "Emit a shell-command status message using FMT and ARGS."
  (apply #'message (concat "Shell command: " fmt) args))

(defun emacs-shell-command--exit-summary (command status)
  "Return a concise summary string for COMMAND and STATUS."
  (format "`%s' exited with status %s" command status))

(defun emacs-shell-command--call-shell (command destination &optional error-buffer)
  "Run COMMAND synchronously, sending stdout to DESTINATION.
ERROR-BUFFER is currently accepted for interface parity but is not
split from stdout in this MVP."
  (ignore error-buffer)
  ;; Use this module's resolved shell rather than the ambient
  ;; `shell-file-name', as the three other call sites here already do.
  ;; The ambient one is whatever the process was started with: under
  ;; make on Windows the environment does not reach the recipe, SHELL is
  ;; unset, and it lands on cmdproxy.exe, which returns 255 for a
  ;; command whose real status is 7.
  (let ((shell (emacs-process-shell-invocation
                command emacs-shell-command-shell-file-name)))
    (apply #'call-process (car shell) nil destination nil (cdr shell))))

(defun emacs-shell-command--call-shell-region
    (start end command destination &optional delete)
  "Run COMMAND synchronously on region START..END into DESTINATION.
A non-nil DELETE removes the region before the output is inserted."
  (let ((shell (emacs-process-shell-invocation
                command emacs-shell-command-shell-file-name)))
    (apply #'call-process-region start end (car shell)
           delete destination nil (cdr shell))))

(defun emacs-shell-command--default-output-name ()
  "Name of the buffer a command writes to when the caller names none."
  (or (bound-and-true-p shell-command-buffer-name)
      emacs-shell-command-output-buffer-name))

(defun emacs-shell-command--async-sentinel-fn (process event)
  "Report the end of an async shell command, like `shell-command-sentinel'.
Nothing is added to the output buffer.  Read PROCESS's own command line
rather than closing over it: NeLisp closure semantics differ from host
Emacs and a closure-based sentinel raised a void-variable error here."
  (when (memq (process-status process) '(exit signal))
    (message "%s: %s."
             (car (cdr (cdr (process-command process))))
             (substring event 0 -1))))

(defun emacs-shell-command--make-process (command output-buffer &optional error-buffer)
  "Start COMMAND asynchronously, writing into OUTPUT-BUFFER.
ERROR-BUFFER is accepted for interface parity but is ignored in this
MVP because the host process bridge does not yet split stderr."
  (ignore error-buffer)
  (let ((proc-name (format "async-shell-command<%s>" command)))
    (make-process
     :name proc-name
     :buffer output-buffer
     :command (list shell-file-name shell-command-switch command)
     :noquery t
     :sentinel #'emacs-shell-command--async-sentinel-fn)))

;;;###autoload
(defun emacs-shell-command--start-async (command output-buffer error-buffer)
  "Run COMMAND asynchronously for `shell-command' and `async-shell-command'."
  (let* ((buffer (emacs-shell-command--prepare-buffer
                  (emacs-shell-command--get-buffer
                   output-buffer
                   emacs-shell-command-async-buffer-name)
                  nil))
         (process (progn
                    (when (fboundp 'shell-command-mode)
                      (with-current-buffer buffer
                        (shell-command-mode)))
                    (emacs-shell-command--make-process
                     command buffer error-buffer))))
    (setq emacs-shell-command-last-async-process process)
    (when (called-interactively-p 'interactive)
      (display-buffer buffer))
    process))

(defun shell-command (command &optional output-buffer error-buffer)
  "Execute COMMAND synchronously and display its output.

Output is written to `*Shell Output*' unless OUTPUT-BUFFER names a
different target.  A non-nil non-buffer designator inserts at point in the
current buffer, leaving point before the output and mark after it.
For a separate output buffer, return the exit status integer from
`call-process'.  When the exit status is non-zero, emit a message and
leave the output in the destination buffer."
  (interactive
   (list (emacs-shell-command--read-command "Shell command: ")))
  (cond
   ((and (eq output-buffer t) emacs-shell-command--orig-shell-command)
      ;; Host C `shell-command-to-string' passes `t' to mean "insert
      ;; output at point in the current buffer," which our polyfill
      ;; cannot honour without reproducing the C subr's narrowing.
      ;; Delegate that one shape to the original subr so the host's
      ;; `shell-command-to-string' keeps working when our polyfill
      ;; shadows the public symbol.
      (funcall emacs-shell-command--orig-shell-command
               command output-buffer error-buffer))
   ((and output-buffer (not (or (bufferp output-buffer) (stringp output-buffer))))
    ;; GNU simple.el's `shell-command-to-string' uses this insertion shape.
    ;; Do not erase or move to point-max: surrounding text must survive.
    (barf-if-buffer-read-only)
    (let ((start (point)))
      (push-mark start t)
      (emacs-shell-command--call-shell command (current-buffer) error-buffer)
      (set-marker (mark-marker) (point) (current-buffer))
      (goto-char start)))
   ((string-match "[ \t]*&[ \t]*\\'" command)
    ;; A trailing `&' means asynchronous, as in simple.el; GNU's
    ;; `async-shell-command' relies on this.
    (emacs-shell-command--start-async
     (substring command 0 (match-beginning 0)) output-buffer error-buffer))
   (t
    (let* ((buffer (emacs-shell-command--prepare-buffer
                    (emacs-shell-command--get-buffer
                     output-buffer
                     (emacs-shell-command--default-output-name))
                    t))
           (status (emacs-shell-command--call-shell command buffer error-buffer)))
      (when (and (integerp status) (/= status 0))
        (emacs-shell-command--message "%s"
                                      (emacs-shell-command--exit-summary
                                       command status)))
      (when (called-interactively-p 'interactive)
        (display-buffer buffer))
      status))))

;;;###autoload
(defun shell-command-on-region (start end command
                                      &optional output-buffer replace-flag
                                      error-buffer display-error-buffer
                                      region-noncontiguous-p)
  "Send region START..END to COMMAND on standard input.

Command output goes to `*Shell Output*' unless OUTPUT-BUFFER is
specified.  When REPLACE-FLAG is non-nil, replace the region with the
command output.  Return the exit status integer."
  (interactive
   (list (region-beginning)
         (region-end)
         (emacs-shell-command--read-command "Shell command on region: ")
         nil
         current-prefix-arg))
  (ignore error-buffer display-error-buffer region-noncontiguous-p)
  ;; As in simple.el, a REPLACE-FLAG, or an OUTPUT-BUFFER that is neither
  ;; a buffer nor a name, puts the output in the current buffer.
  (let* ((here (or replace-flag
                   (and output-buffer
                        (not (or (bufferp output-buffer)
                                 (stringp output-buffer))))))
         (buffer (if here
                     (current-buffer)
                   (emacs-shell-command--prepare-buffer
                    (emacs-shell-command--get-buffer
                     output-buffer
                     (emacs-shell-command--default-output-name))
                    t)))
         (swap (and replace-flag (< start end)))
         status)
    (when here
      (when replace-flag
        (barf-if-buffer-read-only))
      (goto-char (min start end))
      (when replace-flag
        (push-mark (point) t)))
    (setq status (emacs-shell-command--call-shell-region
                  start end command buffer replace-flag))
    (when swap
      (exchange-point-and-mark t))
    (when (and (integerp status) (/= status 0))
      (emacs-shell-command--message "%s"
                                    (emacs-shell-command--exit-summary
                                     command status)))
    (when (and (called-interactively-p 'interactive)
               (not here))
      (display-buffer buffer))
    status))

;;;###autoload
(defun async-shell-command (command &optional output-buffer error-buffer)
  "Execute COMMAND asynchronously and return the process object.

Output is appended to `*Async Shell Command*' unless OUTPUT-BUFFER is
supplied."
  (interactive
   (list (emacs-shell-command--read-command "Async shell command: ")))
  (emacs-shell-command--start-async command output-buffer error-buffer))

(defun emacs-shell-command--install-bindings ()
  "Install M-! / M-| / M-& into `current-global-map'."
  (let ((map (and (fboundp 'current-global-map) (current-global-map))))
    (when (and map (fboundp 'define-key) (fboundp 'kbd))
      (define-key map (kbd "M-!") #'shell-command)
      (define-key map (kbd "M-|") #'shell-command-on-region)
      (define-key map (kbd "M-&") #'async-shell-command))))

(emacs-shell-command--install-bindings)

(provide 'emacs-shell-command)

;;; emacs-shell-command.el ends here
