;;; nemacs-gnu-startup.el --- NeLisp adapter for GNU startup.el -*- lexical-binding: t; -*-

;; This file follows startup.el in the standalone bootstrap image.

(require 'emacs-vars)
(require 'emacs-file-name-handler)
(emacs-fnh-install-quoting)

(defvar frame-initial-frame nil)
(defvar nelisp--command-implementation-specs)
(defvar inhibit-frame-set-background-mode)
(defvar face-font-rescale-alist nil)
(defvar face-ignored-fonts nil)
(defvar scalable-fonts-allowed nil)
;; GNU -Q starts with the menu bar enabled, including on TTY frames.
(defvar menu-bar-mode t)
(defvar tool-bar-mode nil)
(defcustom abbrev-file-name (locate-user-emacs-file "abbrev_defs" ".abbrev_defs")
  "Default file containing the user's abbreviations."
  :type 'file :group 'abbrev)
(defvar abbrevs-changed nil)
(defvar inhibit-x-resources nil)
(defvar package-enable-at-startup t)
(defvar package--builtin-versions
  ;; GNU 31.1 loaddefs.el and `emacs'.
  (copy-tree
   (quote
    ((xref 1 7 0) (window-tool-bar 0 3) (whitespace 13 2 2) (which-key 3 6 1)
     (viper 3 14 2) (verilog-mode 2026 1 18 88738971) (vera-mode 2 28)
     (use-package 2 4 6) (transient 0 13 3) (tramp 2 8 2 31 1) (tramp 0)
     (track-changes 1 5) (timeout 2 1 6) (tildify 4 6 1) (thunk 1 0)
     (tabulated-list 1 0) (svg 1 1) (srecode 1 2) (sql 3 6) (soap-client 3 2 3)
     (so-long 1 1 2) (seq 2 24) (semantic 2 2) (ruby-ts-mode 0 2)
     (ruby-mode 1 2) (python 0 30) (pulse 1 0) (ps-mode 1 1 9) (project 0 12 0)
     (peg 1 0 1) (package-activate 1 1 0) (package 1 1 0) (org 9 8 7)
     (ntlm 2 1 0) (nadvice 1 0) (mixal-mode 0 4) (mh-e 8 6 -4) (meta-mode 1 0)
     (markdown-ts-mode-x 1 0) (markdown-ts-mode 1 0) (map 3 3 1) (let-alist 1 0 6)
     (jsonrpc 1 0 29) (json 1 5) (js 9) (isearchb 1 5) (info-xref 3)
     (image-dired 0 5) (gnus 5 13) (foldout 1 10) (flymake-proc 1 0)
     (flymake 1 4 6) (find-cmd 0 6) (feedmail 11) (faceup 0 0 6) (external-completion 0 1)
     (eshell 2 4 2) (erc 5 6 2 31 1) (epg 1 0 0) (eldoc 1 16 0) (eieio-core 1 4)
     (eglot 1 24 31) (editorconfig 0 11 0) (ediff 2 81 6) (ede 2 0)
     (cond-star 1 0) (compat 31 1 9999) (cl-print 1 0) (cl-lib 1 0)
     (cl-generic 1 0) (cfengine 1 4) (cedet 2 0) (cc-mode 5 35 2)
     (bind-key 2 4 1) (backtrace 1 0) (auth-source-pass 5 0 0) (antlr-mode 3 2 0)
     (ansi-color 3 4 2) (allout-widgets 1 0) (allout 2 3) (emacs 31 1))))
  "Built-in package versions supplied by the startup image.")
(defcustom package-user-dir (locate-user-emacs-file "elpa")
  "Directory containing this user's installed Emacs Lisp packages."
  :type 'directory :group 'applications)
(defcustom package-quickstart-file (locate-user-emacs-file "package-quickstart.el")
  "File containing cached package activation forms."
  :type 'file :group 'applications)
(defcustom package-directory-list
  (let (dirs)
    (dolist (dir load-path (nreverse dirs))
      (when (and (stringp dir)
                 (equal (file-name-nondirectory (directory-file-name dir)) "site-lisp"))
        (push (expand-file-name "elpa" dir) dirs))))
  "Directories containing site-installed Emacs Lisp packages."
  :type '(repeat directory) :group 'applications)

(unless (fboundp 'quietly-read-abbrev-file)
  (autoload 'quietly-read-abbrev-file "abbrev"))

;; The frontend and the runtime have already selected the locale coding
;; system.  GNU's Mule language-environment negotiation remains deferred.
(unless (fboundp 'set-locale-environment)
  (defun set-locale-environment (&optional _locale) nil))

;; The frontend and the runtime have already initialized their editor
;; substrate.  The physical window/terminal is managed by the frontend.
(unless (fboundp 'window-system-initialization)
  (defun window-system-initialization (&optional _display) nil))

;; The TUI frontend supplies its own palette and terminal initialization.
(unless (fboundp 'tty-register-default-colors)
  (defun tty-register-default-colors () nil))
(unless (fboundp 'tty-run-terminal-initialization)
  (defun tty-run-terminal-initialization (_frame &optional _type _run-hook) nil))

(defconst nemacs-gnu-startup--delayed-settings
  '(user-mail-address auto-save-list-file-prefix tutorial-directory
    user-lisp-directory user-lisp-ignored-directories
    auto-save-file-name-transforms project-list-file calc-settings-file ielm-history-file-name
    abbrev-file-name package-user-dir package-quickstart-file package-directory-list))

(defvar nemacs-daemon-name nil
  "Name requested by the launcher, or t for the default daemon.")
(defvar nemacs-gnu-startup--frontend nil)

;; These are normally supplied by C before Lisp startup.  The terminal
;; and server backends are selected by the launcher.
(defun nemacs-gnu-startup-daemon-p ()
  nemacs-daemon-name)

(defun nemacs-gnu-startup--safe-server-dir (dir)
  "Signal like server.el `server-ensure-safe-dir' unless DIR is safe.
Create DIR with mode 0700 when missing.  DIR must be a real directory (not
a symlink) owned by this user and inaccessible to others: Unix file
permissions are the only authentication of a local-socket client."
  (unless (file-exists-p dir)
    (with-file-modes ?\700 (make-directory dir t)))
  (let* ((attrs (file-attributes dir 'integer))
         (problem
          (cond ((file-symlink-p (directory-file-name dir)) "it is a symlink")
                ((not (eq t (file-attribute-type attrs))) "it is not a directory")
                ((/= (file-attribute-user-id attrs) (user-uid))
                 (format "it is owned by uid %d" (file-attribute-user-id attrs)))
                ((let ((modes (file-modes dir 'nofollow)))
                   (unless (zerop (logand (or modes 0) #o077))
                     (format "it is accessible by others (%03o)" modes)))))))
    (when problem
      (error "`%s' is not a safe directory because %s"
             (expand-file-name dir) problem))))

(defun nemacs-gnu-startup--server-start (&optional leave-dead inhibit-prompt)
  "Start the NeLisp listener in place of server.el `server-start'.
With LEAVE-DEAD (interactively a prefix argument) stop the server instead.
As GNU: a live server of another Emacs under this name is left alone with
a warning; this editor's own listener under another name is replaced; a
stale socket is removed before binding; the socket directory must be safe
and the socket is created under mode 0700."
  (ignore inhibit-prompt)
  (let ((own-file (and server-process (process-live-p server-process)
                       (process-get server-process :server-file))))
    (cond
     (leave-dead
      (when server-process
        (delete-process server-process)
        (setq server-process nil server-mode nil)
        (when (and (stringp own-file) (file-exists-p own-file))
          (delete-file own-file))))
     ((and own-file (equal own-file (server--file-name)))
      server-process)
     (t
      (when own-file
        (delete-process server-process)
        (setq server-process nil)
        (when (file-exists-p own-file) (delete-file own-file)))
      (if (and (fboundp 'server-running-p)
               (eq (server-running-p server-name) t))
          (display-warning
           'server
           (format "Unable to start the Emacs server.
There is an existing Emacs server, named %S.
To start the server in this Emacs process, stop the existing
server or call `M-x server-force-delete' to forcibly disconnect it."
                   server-name)
           :warning)
        (nemacs-gnu-startup--safe-server-dir server-socket-dir)
        (let ((file (server--file-name)))
          ;; server.el removes a stale socket after the liveness check; the
          ;; listener itself never unlinks (process.c binds as is).
          (when (file-exists-p file)
            (delete-file file)))
        (emacs-server-client-polyfills-install)
        (with-file-modes ?\700
          (nemacs-server-start)))))))

(defun nemacs-gnu-startup--display-splash (&optional _displayable-buffers)
  "Display the NeLisp splash in the frame selected by GNU startup."
  (when-let* ((buffer (emacs-startup-screen-create)))
    (switch-to-buffer buffer)))

(defvar nemacs-gnu-startup-frame-open-function nil
  "Function that opens the GUI frontend's frame, or nil.
Called from GNU's `frame-initialize' slot: after early-init and
`before-init-hook', before the user init file, as GNU creates its X frame.")

(defun nemacs-gnu-startup--prepare-frame ()
  "Expose the initial editor frame before processing user init."
  (when (and initial-window-system
             (memq nemacs-gnu-startup--frontend '(xcb win32)))
    (setq frame-initial-frame (selected-frame)
          emacs-display-system initial-window-system)
    (modify-frame-parameters
     frame-initial-frame
     (if (eq nemacs-gnu-startup--frontend 'xcb)
         (list '(window-system . x) (cons 'display (getenv "DISPLAY")))
       (list (cons 'window-system initial-window-system))))
    (when (functionp nemacs-gnu-startup-frame-open-function)
      (funcall nemacs-gnu-startup-frame-open-function))))

(defun nemacs-gnu-startup--set-xcb-fringe-defaults (frame)
  "Give FRAME the XCB backend's zero-width fringe defaults.
Resolve FRAME's numeric fringe widths after early-init and before regular init.
Existing frame values win, then INITIAL-FRAME-ALIST, DEFAULT-FRAME-ALIST,
and finally the XCB backend's zero-width default."
  (dolist (parameter '(left-fringe right-fringe))
    (unless (numberp (frame-parameter frame parameter))
      (let* ((initial (and (boundp 'initial-frame-alist)
                           (cdr (assq parameter initial-frame-alist))))
             (default (and (boundp 'default-frame-alist)
                           (cdr (assq parameter default-frame-alist))))
             (width (cond ((numberp initial) initial)
                          ((numberp default) default)
                          (t 0))))
        (modify-frame-parameters frame (list (cons parameter width)))))))

(defun nemacs-gnu-startup--publish-frame-kind ()
  "Publish the selected GUI kind on the frame before the regular user init."
  (when (and initial-window-system
             (memq nemacs-gnu-startup--frontend '(xcb win32)))
    (setq window-system initial-window-system)
    ;; The Lisp-facing frame registry is separate from the shared frame
    ;; backend.  Only update frames represented by the known alist provider.
    (when (and (fboundp 'emacs-frame--runtime-frame-object-p)
               (emacs-frame--runtime-frame-object-p frame-initial-frame)
               (fboundp 'emacs-frame--runtime-set))
      (emacs-frame--runtime-set frame-initial-frame 'backend
                                initial-window-system))))

(defun nemacs-gnu-startup--apply-frame-settings ()
  "Apply user frame parameters to NeLisp's initial GUI frame."
  (when frame-initial-frame
    (modify-frame-parameters frame-initial-frame default-frame-alist)
    (modify-frame-parameters frame-initial-frame initial-frame-alist)))

(defun nemacs-gnu-startup-run (batch-p arguments &optional frontend)
  "Run GNU startup with ARGUMENTS and a NeLisp FRONTEND.
BATCH-P is the noninteractive bit normally set by emacs.c."
  (let* ((override (getenv "NEMACS_USER_EMACS_DIRECTORY"))
         (default-path (delete-dups (copy-sequence load-path)))
         (search-path (getenv "EMACSLOADPATH"))
         (windows-p (eq system-type 'windows-nt))
         (windows-login (or (getenv "USERNAME") (getenv "LOGNAME")
                            (getenv "USER") "unknown"))
         (nemacs-gnu-startup--frontend frontend))
    (setq user-real-login-name
          (if windows-p windows-login
            (or (user-login-name (user-real-uid)) "unknown"))
          user-login-name
          (if windows-p windows-login
            (or (getenv "LOGNAME") (getenv "USER")
                (user-login-name (user-uid)) "unknown"))
          noninteractive batch-p
          initial-window-system
          (and (not batch-p)
               (pcase frontend
                 ('xcb 'x)
                 ('win32 'w32)))
          command-line-args
          (append (list (or invocation-name "nemacs"))
                  (when (and override (not (equal override "")))
                    (list "--init-directory" override))
                  arguments)
          initial-environment (copy-sequence process-environment)
          charset-map-path (list (expand-file-name "charsets" data-directory))
          custom-delayed-init-variables
          (delete-dups (append (reverse nemacs-gnu-startup--delayed-settings)
                               (and (listp custom-delayed-init-variables)
                                    custom-delayed-init-variables))))
    (setq load-path
          (if search-path
              (apply #'append
                     (mapcar (lambda (dir) (if dir (list dir) default-path))
                             (parse-colon-path search-path)))
            default-path))
    ;; The daemon and interactive editors serve emacsclient on a local
    ;; socket, as GNU does where `make-network-process' supports
    ;; :family local (server.el's default for `server-use-tcp').
    (when (or nemacs-daemon-name
              (and (not batch-p) (memq frontend '(xcb tty))))
      (require 'emacs-server-client-polyfills)
      (require 'server)
      (setq server-use-tcp nil
            server-socket-dir
            (or (getenv "NEMACS_SERVER_SOCKET_DIR") server-socket-dir
                (let ((runtime (getenv "XDG_RUNTIME_DIR")))
                  (and runtime (file-directory-p runtime)
                       (expand-file-name "emacs" runtime)))
                (expand-file-name (format "emacs%d" (user-uid))
                                  (or (getenv "TMPDIR") "/tmp"))))
      (defalias 'server-start #'nemacs-gnu-startup--server-start)
      ;; The public command owns the declaration, even though its function
      ;; object is also bound to the startup implementation.
      (unless nelisp--command-implementation-specs
        (setq nelisp--command-implementation-specs (make-hash-table :test 'eq)))
      (puthash (symbol-function 'nemacs-gnu-startup--server-start)
               (vector '((server-start interactive "P"))
                       '(nemacs-gnu-startup--server-start))
               nelisp--command-implementation-specs))
    (defalias 'daemonp #'nemacs-gnu-startup-daemon-p)
    ;; GNU applies these operations to the frame it creates.  NeLisp's
    ;; platform frontend owns the corresponding terminal and display work.
    (when (and initial-window-system (eq frontend 'xcb))
      (load "term/common-win" nil t)
      (cl-defmethod handle-args-function (args &context (window-system x))
        (x-handle-args args))
      (provide 'x-win))
    ;; The Win32 frontend owns its native display setup.  Satisfy GNU startup's
    ;; window-system contract without loading w32-win.el, whose native GUI
    ;; dependencies are not part of the headless PE image.
    (when (and initial-window-system (eq frontend 'win32))
      (cl-defmethod handle-args-function (args &context (window-system w32))
        args)
      (cl-defmethod window-system-initialization
          (&context (window-system w32) &optional _display)
        nil)
      (provide 'w32-win))
    (defalias 'frame-initialize #'nemacs-gnu-startup--prepare-frame)
    (when initial-window-system
      (defalias 'frame-notice-user-settings
        #'nemacs-gnu-startup--apply-frame-settings))
    (defalias 'startup--setup-quote-display (lambda (&rest _) nil))
    (defalias 'display-startup-screen #'nemacs-gnu-startup--display-splash)
    ;; GUI frontends attach after GNU startup returns.  Defer their pre-attach
    ;; background-mode probe; keep the caller's setting for other frontends
    ;; and restore it before the GUI frontend starts.
    (let* ((xcb-startup (and initial-window-system (eq frontend 'xcb)))
           (gui-startup (and initial-window-system
                             (memq frontend '(xcb win32))))
           (original-init-loader
            (and (fboundp 'startup--load-user-init-file)
                 (symbol-function 'startup--load-user-init-file)))
           (original-rescale-predicate
            (and gui-startup
                 (fboundp 'startup--rescale-elt-match-p)
                 (symbol-function 'startup--rescale-elt-match-p)))
           (inhibit-frame-set-background-mode
            (or (and (boundp 'inhibit-frame-set-background-mode)
                     inhibit-frame-set-background-mode)
                gui-startup)))
      (unwind-protect
          (progn
            ;; GNU calls this once for early-init (LOAD-DEFAULTS nil), then
            ;; for regular init/default.el (LOAD-DEFAULTS non-nil).  Keep
            ;; early-init's terminal view, publishing the GUI kind only at
            ;; the latter.
            (when original-init-loader
              (fset 'startup--load-user-init-file
                    (lambda (filename-function &optional alternate-filename-function load-defaults)
                      ;; GNU has now parsed --init-directory. Refresh the
                      ;; default cache before evaluating either init file.
                      (when (fboundp 'nelisp--initialize-native-cache-path)
                        (nelisp--initialize-native-cache-path))
                      (when (and gui-startup load-defaults)
                        (nemacs-gnu-startup--publish-frame-kind)
                        (when xcb-startup
                          (nemacs-gnu-startup--set-xcb-fringe-defaults
                           frame-initial-frame)))
                      (funcall original-init-loader filename-function
                               alternate-filename-function load-defaults))))
            ;; Before a GUI frontend attaches, the default face can still
            ;; have no realized font object.  GNU's predicate only needs to
            ;; rescale an existing font; let all real font objects use its
            ;; genuine matching behavior.
            (when original-rescale-predicate
              (fset 'startup--rescale-elt-match-p
                    (lambda (font-pattern font-object)
                      (if (or (null font-object)
                              (eq font-object 'unspecified))
                          nil
                        (funcall original-rescale-predicate
                                 font-pattern font-object)))))
            (if noninteractive
                (condition-case-unless-debug err
                    (normal-top-level)
                  (error
                   (message "%s" (error-message-string err))
                   (kill-emacs 255)))
              ;; keyboard.c top_level_1 runs the top-level form under
              ;; cmd_error: an error escaping startup (e.g. from
              ;; `emacs-startup-hook') is reported and the editor goes on to
              ;; its command loop instead of exiting.
              (condition-case err
                  (normal-top-level)
                (error
                 (if nemacs-daemon-name
                     ;; keyboard.c: an error before a daemon is initialized
                     ;; is fatal; GNU reports it and exits 255.
                     (progn
                       (message "Unable to start daemon: %s; exiting"
                                (error-message-string err))
                       (kill-emacs 255))
                   (if (functionp command-error-function)
                       (funcall command-error-function err "" nil)
                     (message "%s" (error-message-string err))))))))
        (when original-init-loader
          (fset 'startup--load-user-init-file original-init-loader))
        (when original-rescale-predicate
          (fset 'startup--rescale-elt-match-p
                original-rescale-predicate))))))

(provide 'nemacs-gnu-startup)
;;; nemacs-gnu-startup.el ends here
