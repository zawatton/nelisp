;;; emacs-process-builtins-test.el --- ERT for emacs-process  -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the Layer 2 process API (Track I).  Under host Emacs
;; the unprefixed bridges are gated off; the substrate's
;; delegate-or-signal pattern dispatches to host's C primitives so
;; the prefixed `emacs-process-*' API exercises the live process
;; surface.  Featurep / fboundp / boundp parity is checked
;; separately.  Subprocess tests are gated on `/bin/sh' /
;; `/bin/echo' availability so they skip cleanly when the host
;; doesn't provide a POSIX shell.

;;; Code:

(require 'ert)
(require 'emacs-process-builtins)
(require 'cl-lib)

(defmacro emacs-process-builtins-test--skip-unless-shell (&rest body)
  "Run BODY only when /bin/sh + /bin/echo are present."
  (declare (indent 0) (debug (body)))
  `(if (and (file-executable-p "/bin/sh")
            (file-executable-p "/bin/echo"))
       (progn ,@body)
     (ert-skip "shell not available")))

;;;; A. Load cleanly + fboundp / boundp parity

(ert-deftest emacs-process-builtins-test/require-loads-cleanly ()
  (should (featurep 'emacs-process-builtins))
  (should (featurep 'emacs-process))
  (dolist (sym '(call-process call-process-region process-file
                 start-process make-process
                 processp process-list process-status
                 process-exit-status process-buffer process-name
                 process-command process-live-p process-id process-mark
                 set-process-filter set-process-sentinel
                 accept-process-output signal-process kill-process
                 process-send-string process-send-eof delete-process
                 shell-command shell-command-to-string))
    (should (fboundp sym)))
  (dolist (sym '(shell-file-name shell-command-switch explicit-shell-file-name))
    (should (boundp sym))))

;;;; B. delegate-p detects host bindings

(ert-deftest emacs-process-builtins-test/delegate-p-detects-host ()
  ;; Under host Emacs, call-process is a C primitive and is NOT our
  ;; substrate, so delegate-p should return non-nil.
  (should (emacs-process--delegate-p 'call-process)))

(ert-deftest emacs-process-builtins-test/delegate-p-rejects-recursive-alias ()
  ;; If we deliberately bind a name to its own substrate, delegate-p
  ;; should detect the recursion path and return nil.
  (let ((before (and (fboundp 'emacs-process-builtins-test--probe)
                     (symbol-function
                      'emacs-process-builtins-test--probe))))
    (defalias 'emacs-process-emacs-process-builtins-test--probe
      #'emacs-process-call-process)
    (defalias 'emacs-process-builtins-test--probe
      #'emacs-process-emacs-process-builtins-test--probe)
    (unwind-protect
        (should-not (emacs-process--delegate-p
                     'emacs-process-builtins-test--probe))
      (when before
        (defalias 'emacs-process-builtins-test--probe before)))))

(ert-deftest emacs-process-builtins-test/delegate-public-wrapper-uses-standalone-primitive ()
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq)))
    (emacs-standalone-register-primitive
     'emacs-process-builtins-test-delegate
     (lambda (a b) (+ a b)))
    (should (= 7 (emacs-process-delegate
                  'emacs-process-builtins-test-delegate
                  '(3 4))))))

;;;; C. call-process — basic stdout capture

(ert-deftest emacs-process-builtins-test/call-process-echo-roundtrip ()
  (emacs-process-builtins-test--skip-unless-shell
    (with-temp-buffer
      (let ((rc (emacs-process-call-process
                 "/bin/echo" nil t nil "hello-process")))
        (should (eq rc 0))
        (should (string-match "hello-process" (buffer-string)))))))

(ert-deftest emacs-process-builtins-test/call-process-captures-git-output ()
  (if (not (executable-find "git"))
      (ert-skip "git not available")
    (with-temp-buffer
      (let ((rc (emacs-process-call-process "git" nil t nil "--version")))
        (should (eq rc 0))
        (should (string-match-p "\\`git version " (buffer-string)))))))

;;;; D. call-process — exit-status non-zero on failure

(ert-deftest emacs-process-builtins-test/call-process-failure-non-zero ()
  (emacs-process-builtins-test--skip-unless-shell
    (with-temp-buffer
      (let ((rc (emacs-process-call-process
                 "/bin/sh" nil t nil "-c" "exit 7")))
        (should (eq rc 7))))))

(ert-deftest emacs-process-builtins-test/call-process-uses-nelisp-process-in-standalone ()
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq))
        (captured nil))
    (cl-letf (((symbol-function 'nelisp-call-process)
               (lambda (&rest args)
                 (setq captured args)
                 23)))
      (should (eq (emacs-process-call-process
                   "/bin/tool" nil t nil "arg1" "arg2")
                  23))
      (should (equal captured
                     '("/bin/tool" nil t nil "arg1" "arg2"))))))

(ert-deftest emacs-process-builtins-test/call-process-prefers-package-prefixed-nelisp-process ()
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq))
        (captured nil)
        (had-new (fboundp 'nelisp-process-call-process))
        (before-new (and (fboundp 'nelisp-process-call-process)
                         (symbol-function 'nelisp-process-call-process)))
        (had-old (fboundp 'nelisp-call-process))
        (before-old (and (fboundp 'nelisp-call-process)
                         (symbol-function 'nelisp-call-process))))
    (unwind-protect
        (progn
          (fset 'nelisp-process-call-process
                (lambda (&rest args)
                  (setq captured args)
                  31))
          (fset 'nelisp-call-process
                (lambda (&rest _)
                  (error "package-prefixed delegate should win")))
          (should (eq (emacs-process-call-process
                       "/bin/new" nil nil nil "--ok")
                      31))
          (should (equal captured '("/bin/new" nil nil nil "--ok"))))
      (if had-new
          (fset 'nelisp-process-call-process before-new)
        (fmakunbound 'nelisp-process-call-process))
      (if had-old
          (fset 'nelisp-call-process before-old)
        (fmakunbound 'nelisp-call-process)))))

(ert-deftest emacs-process-builtins-test/call-process-soft-loads-nelisp-process ()
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq))
        (required nil)
        (had-new (fboundp 'nelisp-process-call-process))
        (before-new (and (fboundp 'nelisp-process-call-process)
                         (symbol-function 'nelisp-process-call-process)))
        (had-old (fboundp 'nelisp-call-process))
        (before-old (and (fboundp 'nelisp-call-process)
                         (symbol-function 'nelisp-call-process))))
    (unwind-protect
        (progn
          (when had-new
            (fmakunbound 'nelisp-process-call-process))
          (when had-old
            (fmakunbound 'nelisp-call-process))
          (cl-letf (((symbol-function 'require)
                     (lambda (feature &optional _filename _noerror)
                       (setq required feature)
                       (fset 'nelisp-call-process
                             (lambda (&rest _args) 37))
                       t)))
            (should (eq (emacs-process-call-process "/bin/soft" nil nil nil)
                        37))
            (should (eq required 'nelisp-process))))
      (if had-new
          (fset 'nelisp-process-call-process before-new)
        (fmakunbound 'nelisp-process-call-process))
      (if had-old
          (fset 'nelisp-call-process before-old)
        (fmakunbound 'nelisp-call-process)))))

(ert-deftest emacs-process-builtins-test/call-process-prefers-registered-primitive ()
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq)))
    (emacs-standalone-register-primitive
     'call-process
     (lambda (&rest args)
       (and (equal args '("/bin/primitive" nil nil nil))
            77)))
    (cl-letf (((symbol-function 'nelisp-call-process)
               (lambda (&rest _)
                 (error "registered primitive should win"))))
      (should (eq (emacs-process-call-process "/bin/primitive" nil nil nil)
                  77)))))

(ert-deftest emacs-process-builtins-test/call-process-region-uses-nelisp-process ()
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq))
        (captured nil))
    (cl-letf (((symbol-function 'nelisp-call-process-region)
               (lambda (&rest args)
                 (setq captured args)
                 24)))
      (should (eq (emacs-process-call-process-region
                   1 5 "/bin/filter" nil t nil "--flag")
                  24))
      (should (equal captured
                     '(1 5 "/bin/filter" nil t nil "--flag"))))))

;;;; E. shell-command-to-string

(ert-deftest emacs-process-builtins-test/shell-command-to-string-captures ()
  (emacs-process-builtins-test--skip-unless-shell
    (let ((out (emacs-process-shell-command-to-string "echo abc")))
      (should (stringp out))
      (should (string-match "abc" out)))))

;;;; F. processp on non-process returns nil

(ert-deftest emacs-process-builtins-test/processp-non-process-nil ()
  (should-not (emacs-process-processp "not-a-process"))
  (should-not (emacs-process-processp 42))
  (should-not (emacs-process-processp nil)))

;;;; G. process-list returns a list

(ert-deftest emacs-process-builtins-test/process-list-is-list ()
  (let ((lst (emacs-process-process-list)))
    (should (listp lst))))

;;;; H. start-process returns a process object that is processp

(ert-deftest emacs-process-builtins-test/start-process-roundtrip ()
  (emacs-process-builtins-test--skip-unless-shell
    (let ((proc (ignore-errors
                  (emacs-process-start-process
                   "test-proc" nil "/bin/sh" "-c" "exit 0"))))
      (when proc
        (should (emacs-process-processp proc))
        ;; Wait for it to terminate.
        (while (eq (emacs-process-process-status proc) 'run)
          (accept-process-output nil 0.05))
        (should (memq (emacs-process-process-status proc)
                      '(exit signal)))
        (emacs-process-delete-process proc)))))

(ert-deftest emacs-process-builtins-test/make-process-standalone-fallback-object ()
  "Standalone fallback should return a process-shaped object."
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq))
        (emacs-process--fallback-processes nil)
        (emacs-process--fallback-next-pid 10000)
        (captured nil)
        (sentinel-events nil))
    (emacs-standalone-register-primitive
     'call-process
     (lambda (&rest args)
       (setq captured args)
       (when (bufferp (nth 2 args))
         (with-current-buffer (nth 2 args)
           (insert "fallback-output")))
       0))
    (let* ((buffer (generate-new-buffer " *fallback-process*"))
           (proc (unwind-protect
                     (emacs-process-make-process
                      :name "fallback"
                      :buffer buffer
                      :command '("/bin/sh" "-c" "printf fallback-output")
                      :sentinel (lambda (process event)
                                  (push (list process event)
                                        sentinel-events)))
                   nil)))
      (unwind-protect
          (progn
            (should (emacs-process-processp proc))
            (should (memq proc (emacs-process-process-list)))
            (should (equal (emacs-process-process-name proc) "fallback"))
            (should (equal (emacs-process-process-command proc)
                           '("/bin/sh" "-c" "printf fallback-output")))
            (should (eq (emacs-process-process-buffer proc) buffer))
            (should (eq (emacs-process-process-status proc) 'exit))
            (should (= (emacs-process-process-exit-status proc) 0))
            (should (= (emacs-process-process-id proc) 10000))
            (should (equal (nth 0 captured) "/bin/sh"))
            (should (null (nth 1 captured)))
            (should (eq (nth 2 captured) buffer))
            (should (null (nth 3 captured)))
            (should (equal (nthcdr 4 captured)
                           '("-c" "printf fallback-output")))
            (should (equal (with-current-buffer buffer (buffer-string))
                           "fallback-output"))
            (should (= (length sentinel-events) 1))
            (should (eq (caar sentinel-events) proc))
            (should (equal (cadar sentinel-events) "finished\n"))
            (should (eq (emacs-process-delete-process proc) proc))
            (should-not (memq proc (emacs-process-process-list))))
        (kill-buffer buffer)))))

(ert-deftest emacs-process-builtins-test/native-pid-bypasses-wrapper-accessor ()
  "Native process vectors carry their own PID, independent of wrappers."
  (let ((native (vector 'native-process 4242 -1 0 0 -1))
        (wrapper 'host-process-wrapper))
    (cl-letf (((symbol-function 'nelisp-process-object-p)
               (lambda (object) (memq object (list native wrapper))))
              ((symbol-function 'nelisp-process-pid)
               (lambda (process)
                 (if (eq process wrapper) 5151
                   (error "wrapper PID accessor received a native vector")))))
      (should (= (emacs-process-process-id native) 4242))
      (should (= (emacs-process-process-id wrapper) 5151)))))

(ert-deftest emacs-process-builtins-test/native-posix-signal-uses-vector-pid ()
  "POSIX process operations do not pass native vectors to wrapper accessors."
  (require 'emacs-process-posix-signals)
  (let ((native (vector 'native-process 4242 -1 0 0 -1))
        syscall-args)
    (cl-letf (((symbol-function 'nelisp-process-object-p)
               (lambda (object) (eq object native)))
              ((symbol-function 'nelisp-process-pid)
               (lambda (_process)
                 (error "wrapper PID accessor received a native vector")))
              ((symbol-function 'emacs-process-posix--syscall)
               (lambda (&rest args) (setq syscall-args args) 0)))
      (should (= (emacs-process-posix--signal native 'TERM) 0))
      (should (= (nth 2 syscall-args) 4242)))))

(ert-deftest emacs-process-builtins-test/make-process-uses-native-nelisp-object ()
  "Standalone native process builtins should be preferred over fallback."
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq))
        (emacs-process--fallback-processes nil)
        (emacs-process--native-process-metadata nil)
        ;; Use the native six-slot process shape; this fake backend uses pipes.
        (process-connection-type nil)
        ;; A directory would add the cwd shell wrapper around the command.
        (default-directory nil)
        (native (vector 'native-process 4242 -1 0 0 -1))
        (captured nil)
        (status-code 0)
        (output "native-output")
        (filter-chunks nil)
        (sentinel-events nil)
        (deleted nil)
        (written nil)
        (closed nil))
    (cl-letf (((symbol-function 'nelisp-process-object-p)
               (lambda (object) (eq object native)))
              ((symbol-function 'nelisp-process-start-process)
               (lambda (&rest args)
                 (setq captured args)
                 native))
              ((symbol-function 'nelisp-process-status)
               (lambda (_process) status-code))
              ((symbol-function 'nelisp-process-exit-status)
               (lambda (_process) 0))
              ((symbol-function 'nelisp-process-pid)
               (lambda (_process) 4242))
              ((symbol-function 'nelisp-process-poll)
               (lambda (_process)
                 (if (= status-code 0)
                     [0 0 -1]
                   [1 1 0])))
              ((symbol-function 'nelisp-process-read-output)
               (lambda (_process _limit &optional _raw)
                 (prog1 output
                   (setq output nil))))
              ((symbol-function 'nelisp-process-write)
               (lambda (process string)
                 (push (list process string) written)
                 (length string)))
              ((symbol-function 'nelisp-process-close-stdin)
               (lambda (process)
                 (push process closed)
                 t))
              ((symbol-function 'nelisp-process-delete)
               (lambda (_process)
                 (setq deleted t)
                 nil)))
      (let ((buffer (generate-new-buffer " *native-process*")))
        (unwind-protect
            (let ((proc (emacs-process-make-process
                         :name "native"
                         :buffer buffer
                         :command '("/bin/sh" "-c" "printf native-output")
                         :filter (lambda (_process chunk)
                                   (push chunk filter-chunks)
                                   ;; A custom filter owns buffer insertion.
                                   (with-current-buffer buffer (insert chunk)))
                         :sentinel (lambda (_process event)
                                     (push event sentinel-events)))))
              (should (eq proc native))
              (should (equal captured
                             '("/bin/sh" "-c" "printf native-output")))
              (should (emacs-process-processp proc))
              (should (memq proc (emacs-process-process-list)))
              (should (eq (emacs-process-process-status proc) 'run))
              (should (= (emacs-process-process-id proc) 4242))
              (should (equal (emacs-process-process-name proc) "native"))
              (should (equal (emacs-process-process-command proc)
                             '("/bin/sh" "-c" "printf native-output")))
              (should (eq (emacs-process-process-buffer proc) buffer))
              (should (null (emacs-process-process-send-string
                             proc "native-input")))
              (should (equal written
                             (list (list native "native-input"))))
              (should (null (emacs-process-process-send-eof proc)))
              (should (equal closed (list native)))
              (setq status-code 1)
              (should (emacs-process-accept-process-output proc 0 0 t))
              (should (equal (with-current-buffer buffer (buffer-string))
                             "native-output"))
              (should (equal filter-chunks '("native-output")))
              (should (equal sentinel-events '("finished\n")))
              (should (eq (emacs-process-process-status proc) 'exit))
              (should (= (emacs-process-process-exit-status proc) 0))
              (should (eq (emacs-process-delete-process proc) proc))
              (should deleted)
              (should (equal closed (list native native)))
              (should-not (memq proc (emacs-process-process-list))))
          (kill-buffer buffer))))))

(ert-deftest emacs-process-builtins-test/native-poll-pump-git-probe ()
  "Native poll pump drains filter output and fires a sentinel once."
  (let ((emacs-standalone-force-mode t)
        (emacs-standalone--primitives (make-hash-table :test 'eq))
        (emacs-process--native-process-metadata nil)
        ;; Use the native six-slot process shape; this fake backend uses pipes.
        (process-connection-type nil)
        (native (vector 'native-process 4242 -1 0 0 -1))
        (status-code 0)
        (poll-events (list [0 0 -1] [1 1 0]))
        (output "git version 2.test\n")
        (filter-chunks nil)
        (sentinel-events nil))
    (cl-letf (((symbol-function 'nelisp-process-object-p)
               (lambda (object) (eq object native)))
              ((symbol-function 'nelisp-process-start-process)
               (lambda (&rest _args) native))
              ((symbol-function 'nelisp-process-status)
               (lambda (_process) status-code))
              ((symbol-function 'nelisp-process-exit-status)
               (lambda (_process) 0))
              ((symbol-function 'nelisp-process-poll)
               (lambda (_process)
                 (let ((event (or (pop poll-events) [0 1 0])))
                   (when (/= (aref event 1) 0)
                     (setq status-code 1))
                   event)))
              ((symbol-function 'nelisp-process-read-output)
               (lambda (_process _limit &optional _raw)
                 (prog1 output
                   (setq output nil)))))
      (let ((proc (emacs-process-make-process
                   :name "git-probe"
                   :command '("git" "--version")
                   :filter (lambda (_process chunk)
                             (push chunk filter-chunks))
                   :sentinel (lambda (_process event)
                               (push event sentinel-events)))))
        (should-not (emacs-process-accept-process-output proc 0 0 t))
        (should (emacs-process-accept-process-output proc 0 0 t))
        (should (equal filter-chunks '("git version 2.test\n")))
        (should (equal sentinel-events '("finished\n")))
        (should-not (emacs-process-accept-process-output proc 0 0 t))))))

(ert-deftest emacs-process-builtins-test/native-stderr-drain-preserves-stream-and-closes ()
  (let ((emacs-process--native-process-metadata nil)
        (process (vector 'native-process 4242 -1 0 0 -1))
        (counts '(3 -11 2 0)) (chunks (list "A\0B" "!\n")) (closed nil)
        (buffer (generate-new-buffer " *stderr-drain*")))
    (unwind-protect
        (cl-letf (((symbol-function 'nl-ffi-memory-allocate) (lambda (_) 'owner))
                  ((symbol-function 'nl-ffi-memory-address) (lambda (_) 100))
                  ((symbol-function 'nl-ffi-memory-release) #'ignore)
                  ((symbol-function 'ptr-read-bytes) (lambda (_pointer _count) (pop chunks)))
                  ((symbol-function 'syscall-direct)
                   (lambda (number fd &rest _)
                     (should (= fd 42))
                     (if (= number 0) (pop counts) (push fd closed)))))
          (emacs-process--native-put-metadata process (list :stderr-fd 42 :stderr-buffer buffer))
          (should (emacs-process--native-drain-stderr process))
          (should (= 42 (emacs-process--native-metadata process :stderr-fd)))
          (should (emacs-process--native-drain-stderr process))
          (should-not (emacs-process--native-metadata process :stderr-fd))
          (should (equal closed '(42)))
          (should (equal (with-current-buffer buffer (buffer-string)) "A\0B!\n")))
      (kill-buffer buffer))))

(ert-deftest emacs-process-builtins-test/native-wait-includes-separate-stderr ()
  (let ((system-type 'gnu/linux)
        (system-configuration "x86_64-unknown-linux-gnu")
        (emacs-process--native-process-metadata nil)
        (process (vector 'native-process 4242 10 0 0 -1))
        (writes nil) (poll-count nil) (alloc-count 0) (release-count 0))
    (cl-letf (((symbol-function 'emacs-process--native-process-p) (lambda (p) (eq p process)))
              ((symbol-function 'emacs-process--native-status-symbol) (lambda (_) 'run))
              ((symbol-function 'nl-ffi-memory-allocate)
               (lambda (size) (setq alloc-count (1+ alloc-count)) (should (> size 0)) 'owner))
              ((symbol-function 'nl-ffi-memory-address) (lambda (_) 100))
              ((symbol-function 'nl-ffi-memory-release)
               (lambda (_) (setq release-count (1+ release-count))))
              ((symbol-function 'ptr-write-u64)
               (lambda (_pointer offset value)
                 (push (list offset value) writes)))
              ((symbol-function 'syscall-direct)
               (lambda (number _pointer count &rest _)
                 (should (= number 7)) (setq poll-count (cons count poll-count)) 0)))
      (emacs-process--native-put-metadata process '(:stderr-fd 42))
      (should (emacs-process-wait-fds 1 nil process t))
      (should (= (car poll-count) 2))
      (setq writes (nreverse writes))
      (should (equal (mapcar #'car writes) '(0 8)))
      (should (equal (sort (mapcar (lambda (record)
                                     (logand (cadr record) #xffffffff))
                                   writes)
                           #'<)
                     '(10 42)))
      (dolist (record writes)
        (let ((packed (cadr record)))
          (should (= (logand (lsh packed -32) #xffff) 1))
          (should (= (lsh packed -48) 0))))
      (should (= alloc-count 1))
      (should (= release-count 1))
      (setq writes nil poll-count nil)
      (emacs-process--native-set-metadata process :filter t)
      (should (emacs-process-wait-fds 1 nil process t))
      (should (= (car poll-count) 1))
      (should (equal writes '((0 4294967338))))
      (should (= alloc-count 2))
      (should (= release-count 2))
      (setq poll-count nil)
      (emacs-process--native-set-metadata process :stderr-fd nil)
      (aset process 2 -1)
      (should-not (emacs-process-wait-fds 1 nil process t))
      (should-not poll-count)
      (should (= alloc-count 2))
      (should (= release-count 2)))))

(ert-deftest emacs-process-builtins-test/process-accessors-and-mutators-roundtrip ()
  "Process accessor and mutator helpers should operate on fallback objects."
  (let ((emacs-process--fallback-processes nil)
        (emacs-process--fallback-next-pid 10000)
        (buffer (generate-new-buffer " *process-accessors*")))
    (unwind-protect
        (let* ((proc (emacs-process-make-process
                      :name "accessors"
                      :buffer buffer
                      :command '("/bin/sh" "-c" "printf accessors")
                      :filter #'ignore
                      :sentinel #'ignore))
               (replacement-buffer (generate-new-buffer " *replacement*")))
          (unwind-protect
              (progn
                (should (functionp (emacs-process-process-filter proc)))
                (should (functionp (emacs-process-process-sentinel proc)))
                (should (bufferp (emacs-process-process-buffer proc)))
                (should (equal (emacs-process-process-plist proc) nil))
                (should (eq (emacs-process-process-query-on-exit-flag proc) t))
                (should (eq (emacs-process-set-process-buffer
                             proc replacement-buffer)
                            replacement-buffer))
                (should (eq (emacs-process-process-buffer proc)
                            replacement-buffer))
                (should (equal (emacs-process-set-process-plist
                                proc '(:alpha 1 :beta 2))
                               '(:alpha 1 :beta 2)))
                (should (equal (emacs-process-process-plist proc)
                               '(:alpha 1 :beta 2)))
                (should (eq (emacs-process-set-process-query-on-exit-flag
                             proc nil)
                            nil))
                (should-not (emacs-process-process-query-on-exit-flag proc))
                (should (eq (emacs-process-set-process-query-on-exit-flag
                             proc t)
                            t))
                (should (emacs-process-process-query-on-exit-flag proc)))
            (ignore-errors (emacs-process-delete-process proc))
            (kill-buffer replacement-buffer)))
      (kill-buffer buffer))))

(ert-deftest emacs-process-builtins-test/process-send-region-uses-region-bytes ()
  "process-send-region should forward the current buffer region as bytes."
  (let ((captured nil))
    (cl-letf (((symbol-function 'emacs-process-process-send-string)
               (lambda (_process string)
                 (setq captured string)
                 string)))
      (with-temp-buffer
        (insert "alpha beta")
        (should (equal (emacs-process-process-send-region
                        'dummy 1 6)
                       "alpha"))
        (should (equal captured "alpha"))))))

;;;; I. shell-file-name + shell-command-switch defaults

(ert-deftest emacs-process-builtins-test/shell-vars-non-empty ()
  (should (stringp (or shell-file-name "/bin/sh")))
  (should (stringp (or shell-command-switch "-c")))
  (should (null explicit-shell-file-name)))

;;;; J. Idempotent require

(ert-deftest emacs-process-builtins-test/require-is-idempotent ()
  (let ((before-cp  (symbol-function 'call-process))
        (before-sc  (symbol-function 'shell-command))
        (before-sp  (symbol-function 'start-process))
        (before-ps  (symbol-function 'process-status)))
    (require 'emacs-process-builtins)
    (should (eq before-cp (symbol-function 'call-process)))
    (should (eq before-sc (symbol-function 'shell-command)))
    (should (eq before-sp (symbol-function 'start-process)))
    (should (eq before-ps (symbol-function 'process-status)))))

(ert-deftest emacs-process-builtins-test/bridge-overwrites-standalone-stubs-in-source ()
  (should (fboundp 'emacs-process-builtins--install-function-p))
  (should-not (emacs-process-builtins--install-function-p 'call-process))
  (let* ((file (locate-library "emacs-process-builtins"))
         (file (if (and file (string-match-p "\\.elc\\'" file))
                   (concat (substring file 0 (- (length file) 1)))
                 file)))
    (should (and file (file-exists-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (sym '(call-process call-process-region process-file start-process
                     make-process processp process-list process-status
                     process-exit-status process-buffer process-name
                     ;; `process-live-p' is GNU subr.el's, not installed here.
                     process-command process-id process-mark
                     set-process-filter set-process-sentinel
                     accept-process-output signal-process kill-process
                     process-send-string process-send-eof delete-process
                     shell-command shell-command-to-string))
        (goto-char (point-min))
        (should (search-forward
                 (format "(when (emacs-process-builtins--install-function-p '%s)"
                         sym)
                 nil t))))))

;;;; K. Standalone-reader stdout capture (nelisp-process async primitives)
;; These exercise the capture path logic directly with mocked
;; `nelisp-process-*' primitives, so they run under host Emacs (where
;; the live `call-process' stays native and the path is gated off).

(ert-deftest emacs-process-builtins-test/capture-available-p ()
  (cl-letf (((symbol-function 'nelisp-process-start) (lambda (&rest _) nil))
            ((symbol-function 'nelisp-process-wait) (lambda (&rest _) nil))
            ((symbol-function 'nelisp-process-read-output) (lambda (&rest _) nil)))
    (should (emacs-process--standalone-capture-available-p))))

(ert-deftest emacs-process-builtins-test/call-process-target-buffer ()
  (with-temp-buffer
    (should (null (emacs-process--call-process-target-buffer nil)))
    (should (null (emacs-process--call-process-target-buffer 0)))
    (should (eq (current-buffer) (emacs-process--call-process-target-buffer t)))
    (should (bufferp (emacs-process--call-process-target-buffer " *named*")))
    (should (null (emacs-process--call-process-target-buffer '(:file "/tmp/out"))))
    ;; A list uses its car (the stdout destination).
    (should (eq (current-buffer) (emacs-process--call-process-target-buffer '(t "errs"))))))

(ert-deftest emacs-process-builtins-test/call-process-target-file ()
  (should (null (emacs-process--call-process-target-file nil)))
  (should (null (emacs-process--call-process-target-file t)))
  (should (equal (emacs-process--call-process-target-file '(:file "/tmp/out"))
                 "/tmp/out"))
  (should (equal (emacs-process--call-process-target-file
                  '((:file "/tmp/stdout") nil))
                 "/tmp/stdout")))

(ert-deftest emacs-process-builtins-test/call-process-stderr-destination ()
  (should (null (emacs-process--call-process-stderr-destination nil)))
  (should (null (emacs-process--call-process-stderr-destination t)))
  (should (null (emacs-process--call-process-stderr-destination '(t nil))))
  (should (equal (emacs-process--call-process-stderr-destination '(t "errs"))
                 "errs")))

(ert-deftest emacs-process-builtins-test/standalone-call-process-captures-stdout ()
  "stdout is drained chunk-by-chunk (to the nil EOF marker) into DESTINATION."
  (let ((chunks (list "hello " "world\n"))
        (waited nil))
    (cl-letf (((symbol-function 'nelisp-process-start)
               (lambda (program &rest _args) (list 'proc program)))
              ((symbol-function 'nelisp-process-read-output)
               (lambda (_proc _n &optional _raw) (pop chunks)))
              ((symbol-function 'nelisp-process-wait)
               (lambda (_proc) (setq waited t) 0)))
      (with-temp-buffer
        (let ((rc (emacs-process--standalone-call-process "/bin/echo" nil t '("hi"))))
          (should (eq rc 0))
          (should waited)
          (should (equal (buffer-string) "hello world\n")))))))

(ert-deftest emacs-process-builtins-test/standalone-call-process-discards-stderr ()
  "A (STDOUT nil) destination opens the null device for stderr."
  (let ((chunks (list "stdout\n"))
        (command nil))
    (cl-letf (((symbol-function 'nelisp-process-start)
               (lambda (&rest args) (setq command args) 'proc))
              ((symbol-function 'nelisp-process-read-output)
               (lambda (_proc _n &optional _raw) (pop chunks)))
              ((symbol-function 'nelisp-process-wait)
               (lambda (_proc) 0)))
      (with-temp-buffer
        (let ((rc (emacs-process--standalone-call-process
                   "/bin/sh" nil (list t nil) '("arg"))))
          (should (eq rc 0))
          (should (string-prefix-p "exec 2>\"$1\"; shift; " (nth 2 command)))
          (should (equal (nth 4 command) "/dev/null"))
          (should (member "/bin/sh" command))
          (should (equal (buffer-string) "stdout\n")))))))

(ert-deftest emacs-process-builtins-test/standalone-call-process-merges-stderr-for-plain-t ()
  "A plain t DESTINATION merges stderr onto stdout."
  (let ((chunks (list "stdout+stderr\n"))
        (command nil))
    (cl-letf (((symbol-function 'nelisp-process-start)
               (lambda (&rest args) (setq command args) 'proc))
              ((symbol-function 'nelisp-process-read-output)
               (lambda (_proc _n &optional _raw) (pop chunks)))
              ((symbol-function 'nelisp-process-wait)
               (lambda (_proc) 0)))
      (with-temp-buffer
        (let ((rc (emacs-process--standalone-call-process
                   "/bin/sh" nil t '("arg"))))
          (should (eq rc 0))
          (should-not (string-match-p "2>" (nth 2 command)))
          (should (equal (buffer-string) "stdout+stderr\n")))))))

(ert-deftest emacs-process-builtins-test/standalone-call-process-routes-stderr-to-file ()
  "A (STDOUT STDERR-FILE) destination passes an absolute stderr path."
  (let ((chunks (list "stdout\n"))
        (command nil)
        (stderr-file "stderr.log"))
    (cl-letf (((symbol-function 'nelisp-process-start)
               (lambda (&rest args) (setq command args) 'proc))
              ((symbol-function 'nelisp-process-read-output)
               (lambda (_proc _n &optional _raw) (pop chunks)))
              ((symbol-function 'nelisp-process-wait)
               (lambda (_proc) 0)))
      (with-temp-buffer
        (let ((rc (emacs-process--standalone-call-process
                   "/bin/sh" nil (list t stderr-file) '("arg"))))
          (should (eq rc 0))
          (should (string-prefix-p "exec 2>\"$1\"; shift; " (nth 2 command)))
          (should (equal (nth 4 command) (expand-file-name stderr-file)))
          (should (equal (buffer-string) "stdout\n")))))))

(ert-deftest emacs-process-builtins-test/standalone-call-process-discards-and-keeps-rc ()
  "nil DESTINATION discards stdout but the non-zero exit code survives."
  (let ((chunks (list "noise-should-be-dropped")))
    (cl-letf (((symbol-function 'nelisp-process-start) (lambda (&rest _) 'p))
              ((symbol-function 'nelisp-process-read-output) (lambda (_p _n &optional _raw) (pop chunks)))
              ((symbol-function 'nelisp-process-wait) (lambda (_p) 3)))
      (with-temp-buffer
        (let ((rc (emacs-process--standalone-call-process "/bin/false" nil nil '())))
          (should (eq rc 3))
          (should (equal (buffer-string) "")))))))

(ert-deftest emacs-process-builtins-test/standalone-call-process-writes-file-destination ()
  "(:file FILE) destinations are written by the standalone capture path."
  (let ((chunks (list "file-output\n"))
        (file (make-temp-file "emacs-process-dest-")))
    (unwind-protect
        (cl-letf (((symbol-function 'nelisp-process-start) (lambda (&rest _) 'p))
                  ((symbol-function 'nelisp-process-read-output)
                   (lambda (_p _n raw)
                     (should raw)
                     (pop chunks)))
                  ((symbol-function 'nelisp-process-wait) (lambda (_p) 0)))
          (let ((rc (emacs-process--standalone-call-process
                     "/bin/echo" nil (list :file file) '("ignored"))))
            (should (eq rc 0))
            (should (equal (with-temp-buffer
                             (insert-file-contents file)
                             (buffer-string))
                           "file-output\n"))))
      (ignore-errors (delete-file file)))))

(ert-deftest emacs-process-builtins-test/standalone-call-process-infile-shell-wrapper ()
  "INFILE is represented through the shell redirection wrapper."
  ;; No usable `default-directory', so no cwd wrapper: this test pins only
  ;; the infile and stderr wrappers.  (A batch `default-directory' is an
  ;; abbreviated "~/..." name, which the cwd helper now expands.)
  (let ((captured nil)
        ;; As in GNU, INFILE is opened before the child starts.
        (input (make-temp-file "emacs-process-infile"))
        (default-directory nil))
    (unwind-protect
        (cl-letf (((symbol-function 'nelisp-process-start)
                   (lambda (&rest command) (setq captured command) 'p))
                  ((symbol-function 'nelisp-process-read-output) (lambda (_p _n &optional _raw) nil))
                  ((symbol-function 'nelisp-process-wait) (lambda (_p) 0)))
          (should (eq (emacs-process--standalone-call-process
                       "/bin/cat" input nil '("--flag"))
                      0))
          (should (equal captured
                         (list emacs-process-shell-file-name
                               emacs-process-shell-command-switch
                               "exec 2>\"$1\"; shift; exec <\"$1\"; shift; exec \"$@\""
                               "emacs-process-call-process"
                               "/dev/null"
                               input
                               "/bin/cat"
                               "--flag"))))
      (delete-file input))))

(ert-deftest emacs-process-builtins-test/process-file-local-uses-call-process ()
  "Local process-file dispatches through the call-process substrate."
  (let ((captured nil))
    (cl-letf (((symbol-function 'emacs-process-call-process)
               (lambda (&rest args) (setq captured args) 0)))
      (should (eq (emacs-process-process-file
                   "/bin/echo" nil t nil "local")
                  0))
      (should (equal captured '("/bin/echo" nil t nil "local"))))))

(ert-deftest emacs-process-builtins-test/process-file-handler-dispatch ()
  "A file-name handler gets first chance to implement process-file."
  (let ((file-name-handler-alist
         (list (cons "\\`/remote:" #'emacs-process-builtins-test--handler)))
        (inhibit-file-name-handlers nil)
        (captured nil))
    (cl-letf (((symbol-function 'emacs-process-builtins-test--handler)
               (lambda (&rest args) (setq captured args) 42)))
      (should (eq (emacs-process-process-file
                   "/remote:/bin/git" nil t nil "--version")
                  42))
      (should (equal captured
                     '(process-file "/remote:/bin/git" nil t nil "--version"))))))

;;;; Standalone capture bridge (fake nelisp-process primitives)

(defmacro emacs-process-builtins-test--with-fake-capture (output &rest body)
  "Run BODY in forced standalone mode with fake capture primitives.
The fake child prints OUTPUT and exits 0; the started command is stored
in `fake-command'."
  (declare (indent 1) (debug (form body)))
  `(let ((emacs-standalone-force-mode t)
         (emacs-standalone--primitives (make-hash-table :test 'eq))
         (fake-command nil)
         (chunks (list ,output)))
     (cl-letf (((symbol-function 'nelisp-process-start)
                (lambda (&rest command) (setq fake-command command) 'fake-proc))
               ((symbol-function 'nelisp-process-wait) (lambda (_p) 0))
               ((symbol-function 'nelisp-process-read-output)
                (lambda (_p _n &optional _raw) (pop chunks))))
       ,@body)))

(ert-deftest emacs-process-builtins-test/standalone-capture-inserts-at-point ()
  (emacs-process-builtins-test--with-fake-capture "XY"
    (with-temp-buffer
      (insert "ab")
      (goto-char 2)
      (should (eq (emacs-process-call-process "/bin/sh" nil t nil "-c" "x") 0))
      (should (equal (buffer-string) "aXYb"))
      (should (= (point) 4)))))

(ert-deftest emacs-process-builtins-test/standalone-capture-buffer-destinations ()
  (emacs-process-builtins-test--with-fake-capture "hi"
    (let ((b (generate-new-buffer " *cp-dest*")))
      (unwind-protect
          (progn
            (should (eq (emacs-process-call-process "/bin/sh" nil b nil) 0))
            (with-current-buffer b
              (should (equal (buffer-string) "hi"))
              (should (= (point) 3))))
        (kill-buffer b))))
  (emacs-process-builtins-test--with-fake-capture "hi"
    (with-temp-buffer
      (should (eq (emacs-process-call-process "/bin/sh" nil '(t nil) nil) 0))
      (should (equal (buffer-string) "hi"))
      (should (equal (nth 4 fake-command) "/dev/null"))))
  (emacs-process-builtins-test--with-fake-capture "hi"
    (with-temp-buffer
      (should (eq (emacs-process-call-process "/bin/sh" nil '(t "/tmp/cp-err") nil) 0))
      (should (equal (nth 4 fake-command) "/tmp/cp-err"))))
  (emacs-process-builtins-test--with-fake-capture "hi"
    (with-temp-buffer
      ;; DESTINATION 0 discards output and returns nil, as GNU does.
      (should (null (emacs-process-call-process "/bin/sh" nil 0 nil)))
      (should (equal (buffer-string) "")))))

(ert-deftest emacs-process-builtins-test/standalone-missing-program-signals ()
  (emacs-process-builtins-test--with-fake-capture ""
    (let ((err (should-error
                (emacs-process-call-process "no-such-prog-xyz" nil t nil)
                :type 'file-missing)))
      (should (equal (car (last err)) "no-such-prog-xyz")))))

(ert-deftest emacs-process-builtins-test/standalone-call-process-region ()
  (emacs-process-builtins-test--with-fake-capture "ABC"
    (with-temp-buffer
      (insert "abc def")
      (should (eq (emacs-process-call-process-region 1 4 "/bin/sh" t t nil) 0))
      (should (equal (buffer-string) " defABC"))
      (should (= (point) 8)))))

(ert-deftest emacs-process-builtins-test/ec-buffer-cons-is-not-a-destination-list ()
  "A `nelisp-ec-buffer' object is a cons cell but a single DESTINATION."
  (let ((ec-buffer (list 'nelisp-ec-buffer (cons :name "x") (cons :point 1))))
    (should-not (emacs-process--destination-list-p ec-buffer))
    (should (eq (emacs-process--call-process-real-destination ec-buffer)
                ec-buffer))
    (should-not (emacs-process--call-process-stderr-destination ec-buffer))
    (should (equal (emacs-process--call-process-command
                    "/bin/sh" nil ec-buffer nil nil)
                   '("/bin/sh")))
    (should (emacs-process--destination-list-p '(t nil)))
    (should (emacs-process--destination-list-p '(:file "f")))
    (should (eq (emacs-process--call-process-real-destination '(t "err")) t))
    (should (equal (emacs-process--call-process-stderr-destination '(t "err"))
                   "err"))))

(ert-deftest emacs-process-builtins-test/standalone-capture-output-is-buffer-free ()
  (emacs-process-builtins-test--with-fake-capture "a\nb\n"
    (should (equal (emacs-process-capture-output "/bin/sh" '("-c" "x"))
                   '(0 . "a\nb\n")))
    (should-not (string-match-p "2>" (nth 2 fake-command)))))

(ert-deftest emacs-process-builtins-test/process-lines-family ()
  (should (fboundp 'process-lines))
  (should (fboundp 'process-lines-ignore-status))
  (emacs-process-builtins-test--skip-unless-shell
    (should (equal (process-lines "/bin/sh" "-c" "printf 'a\\nb\\n'")
                   '("a" "b")))
    (should (equal (process-lines-ignore-status "/bin/sh" "-c" "echo x; exit 1")
                   '("x")))
    (should-error (process-lines "/bin/sh" "-c" "exit 1"))))

(provide 'emacs-process-builtins-test)

;;; emacs-process-builtins-test.el ends here
