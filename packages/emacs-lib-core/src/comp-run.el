;;; comp-run.el --- NeLisp worker for the GNU compilation queue -*- lexical-binding: t; -*-

(require 'cl-lib)

;; Resolve the vendored library without this directory, then load it with
;; the usual search path so GNU's dependencies find their regular providers.
(let* ((directory (file-name-directory load-file-name))
       (search (cl-remove-if
                (lambda (entry)
                  (equal (file-name-as-directory
                          (expand-file-name (or entry default-directory)))
                         directory))
                load-path))
       (library (locate-file "comp-run" search (get-load-suffixes))))
  (unless library
    (signal 'file-missing '("Cannot find the GNU comp-run library")))
  (load library nil 'nomessage t))

(defvar nelisp-comp-async--timer nil)
(defvar nelisp-comp-async--stopping nil)
(defvar nelisp-comp-async--workers (make-hash-table :test 'eq))
(defvar comp--no-native-compile (make-hash-table :test 'equal))
(defvar comp-no-native-file-h (make-hash-table :test 'equal))
(defvar comp-deferred-pending-h)
(defvar nelisp-comp-async--deferred (make-hash-table :test 'equal))

(defun nelisp-comp-async--queue-late (source)
  (unless (or (gethash source comp-no-native-file-h)
              (native--compile-async-skip-p source 'late nil))
    (require 'emacs-cc-comp-1)
    (nelisp--initialize-eln-abi)
    (let ((relative (comp-el-to-eln-rel-filename source)))
      (unless (seq-some (lambda (dir)
                          (let ((file (expand-file-name relative dir)))
                            (and (file-regular-p file)
                                 (not (file-newer-than-file-p source file)))))
                        (comp-eln-load-path-eff))
        (native--compile-async source nil 'late)
        (when (eq (cdr (assoc source comp-files-queue)) 'late)
          (make-hash-table :test 'eq))))))

(defun nelisp-comp-async--will-queue-late-p (source)
  "Return non-nil when SOURCE can use the deferred late queue.
Honor existing pending work and the cache, deny and capability checks used
by `nelisp-comp-async--queue-late'."
  (condition-case err
      (if (gethash source nelisp-comp-async--deferred)
          t
        ;; Match the setup order used by `nelisp-comp-async--queue-late'.
        (require 'emacs-cc-comp-1)
        (nelisp--initialize-eln-abi)
        (and (not (gethash source comp-no-native-file-h))
             (not (native--compile-async-skip-p source 'late nil))
             (not (nelisp-comp-async--skip-unsupported source))
             (let ((relative (comp-el-to-eln-rel-filename source)))
               (not
                (seq-some
                 (lambda (dir)
                   (let ((file (expand-file-name relative dir)))
                     (and (file-regular-p file)
                          (not (file-newer-than-file-p source file)))))
                 (comp-eln-load-path-eff))))))
    (error
     (nelisp-comp-async--fallback source (error-message-string err))
     nil)))

(defun nelisp-comp-async--defer (source definitions)
  "Queue SOURCE for late load of the bytecode DEFINITIONS just installed."
  (condition-case err
      (when-let ((pending (or (gethash source nelisp-comp-async--deferred)
                             (nelisp-comp-async--queue-late source))))
        ;; A reload can supply a new bytecode object while the job runs.
        ;; Replay oldest first so the last definition of each name wins.
        (dolist (entry (nreverse definitions))
          (puthash (car entry) (cdr entry) pending)
          (puthash (car entry) (cdr entry) comp-deferred-pending-h))
        (puthash source pending nelisp-comp-async--deferred))
    (error (nelisp-comp-async--fallback source (error-message-string err)))))

(defun nelisp-comp-async--take-deferred (file)
  (when-let ((pending (gethash file nelisp-comp-async--deferred)))
    (remhash file nelisp-comp-async--deferred)
    (maphash (lambda (name definition)
               (when (eq definition (gethash name comp-deferred-pending-h))
                 (remhash name comp-deferred-pending-h)))
             pending)
    pending))

(defconst nelisp-comp-async--capability 'constant-leaf
  "Compilation unit shape supported by the deferred native loader.")

(defun nelisp-comp-async--skip-unsupported (file)
  "Return non-nil if FILE should stay on bytecode at the current capability."
  (let ((key (expand-file-name file)))
    (or (gethash key comp-no-native-file-h)
        (pcase nelisp-comp-async--capability
          ('constant-leaf
           ;; Bound the work on the caller's thread. The current emitter can
           ;; register only one nullary function returning a small integer.
           (let ((attributes (and (not (file-remote-p key))
                                  (string-suffix-p ".el" key)
                                  (file-regular-p key)
                                  (file-attributes key)))
                 form extra)
             (condition-case err
                 (when (and attributes (<= (file-attribute-size attributes) 4096))
                   (with-temp-buffer
                     (insert-file-contents-literally key nil 0 4097)
                     (when (<= (buffer-size) 4096)
                       (goto-char (point-min))
                       (while (progn
                                (skip-chars-forward " \t\r\n\f")
                                (while (eq (char-after) ?\;)
                                  (forward-line 1)
                                  (skip-chars-forward " \t\r\n\f"))
                                (not (eobp)))
                         (let ((next (read (current-buffer))))
                           (if form (setq extra t) (setq form (list next))))))))
               ((invalid-read-syntax end-of-file file-error)
                (nelisp-comp-async--fallback
                 key (concat "Error: " (error-message-string err)) t)))
             (or (gethash key comp-no-native-file-h)
                 (unless (and (not extra)
                              (pcase (car form)
                                ((or `(defun ,name nil ,value)
                                     `(defun ,name nil ,(pred stringp) ,value))
                                 (and (symbolp name) name
                                      (string-match-p "\\`[A-Za-z_-][A-Za-z0-9_-]*\\'"
                                                      (symbol-name name))
                                      (integerp value) (<= 0 value #x1fffffff)))))
                   (nelisp-comp-async--fallback
                    key "native compiler cannot compile this file yet; using bytecode")
                   t))))))))

(defun nelisp-comp-async--schedule ()
  (unless (or nelisp-comp-async--timer nelisp-comp-async--stopping)
    ;; Give the current turn and short input timers priority over spawning.
    (setq nelisp-comp-async--timer (run-at-time 0.02 nil #'nelisp-comp-async--step)))
  nil)

(defun nelisp-comp-async--log (file message)
  (with-current-buffer (get-buffer-create comp-async-buffer-name)
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert (format "%s: %s\n" file message)))))

(defun nelisp-comp-async--fallback (file reason &optional report)
  (puthash (expand-file-name file) reason comp-no-native-file-h)
  (nelisp-comp-async--log file (format "retaining Lisp code (%s)" reason))
  (when (and report native-comp-async-report-warnings-errors)
    (let ((warning-suppress-types
           (if (eq native-comp-async-report-warnings-errors 'silent)
               (cons '(native-compiler) warning-suppress-types)
             warning-suppress-types)))
      (display-warning 'native-compiler (format "%s: %s" file reason)))))

(defun nelisp-comp-async--command (source load directory)
  (let* ((binary (nelisp--syscall-readlink "/proc/self/exe"))
         (argv (split-string (or (nelisp--syscall-read-file "/proc/self/cmdline" t) "")
                             "\0" t))
         (dump (cadr (member "--cold-load-from" argv)))
         (program (expand-file-name "worker.el" directory))
         (form `(progn
                  (when (fboundp 'nemacs-runtime-dump-reinit)
                    (nemacs-runtime-dump-reinit))
                  (setq load-path ',load-path)
                  (require 'nelisp-comp-async-worker)
                  (nelisp-comp-async-worker ,source ',load ,directory
                                            ',native-comp-eln-load-path
                                            ,native-comp-always-compile))))
    (unless binary (error "Cannot locate the current NeLisp executable"))
    (let ((coding-system-for-write 'utf-8-unix)
          (print-length nil)
          (print-level nil))
      (with-temp-file program
        (insert ";;; -*- lexical-binding: t; coding: utf-8-unix -*-\n")
        (prin1 form (current-buffer))
        (terpri (current-buffer))))
    (append (list binary)
            (when dump
              (list "--cold-load-from"
                    (expand-file-name dump (nelisp--syscall-readlink "/proc/self/cwd"))))
            (list "-l" program))))

(defun nelisp-comp-async--exit-diagnostic (process stderr)
  "Describe a worker that exited before reporting its outcome."
  (let ((status (format "worker exited with status %s" (process-exit-status process))))
    (with-current-buffer stderr
      (save-excursion
        (goto-char (point-min))
        (forward-line 3)
        (let ((end (min (point) (+ (point-min) 1024))))
          (if (= end (point-min)) status
            (concat status ": "
                    (string-trim-right
                     (buffer-substring-no-properties (point-min) end)))))))))

(defun nelisp-comp-async--cleanup (directory buffer stderr)
  (when (buffer-live-p buffer) (kill-buffer buffer))
  (when (buffer-live-p stderr) (kill-buffer stderr))
  (when (file-directory-p directory) (delete-directory directory t)))

(defun nelisp-comp-async--publish (directory output)
  "Install the worker's finished artifact at OUTPUT."
  (let ((artifact (expand-file-name "unit.eln" directory)))
    (condition-case err
        (rename-file artifact output t)
      (file-error
       (unless (memq -18 (cdr err)) (signal (car err) (cdr err)))
       ;; The temp directory and cache can be on different mounts. Stage
       ;; a copy of the finished ELN beside its destination so replacing
       ;; a previously loaded file still uses an atomic rename.
       (let ((staged (make-temp-file (expand-file-name ".install-" (file-name-directory output))
                                     nil ".eln")))
         (unwind-protect
             (progn (copy-file artifact staged t) (rename-file staged output t))
           (when (file-exists-p staged) (delete-file staged))))))))

(defun nelisp-comp-async--done (process _event)
  (when-let ((job (and (not (process-live-p process))
                      (gethash process nelisp-comp-async--workers))))
    (pcase-let* ((`(,file ,load ,directory ,buffer ,stderr) job)
                 (pending (nelisp-comp-async--take-deferred file)))
      (remhash process nelisp-comp-async--workers)
      (remhash file comp-async-compilations)
      (unwind-protect
          (unless nelisp-comp-async--stopping
            (condition-case err
                (let* ((result-path (expand-file-name "result" directory))
                       (result (and (file-readable-p result-path)
                                    (read (nelisp--syscall-read-file result-path t)))))
                  (pcase result
                    (`(,(and status (or 'compiled 'cached)) ,output)
                     (when (eq status 'compiled)
                       (nelisp-comp-async--publish directory output))
                     (remhash (expand-file-name file) comp-no-native-file-h)
                     (nelisp-comp-async--log
                      file (format "%s %s"
                                   (if (eq status 'compiled) "compiled to" "using cached")
                                   output))
                     (nelisp-comp-async--report-output process buffer stderr)
                     (when (and load output)
                       (require 'emacs-cc-comp-2)
                       (let ((comp-deferred-pending-h (or pending comp-deferred-pending-h)))
                         (native-elisp-load output (eq load 'late)))))
                    (`(fallback ,reason) (nelisp-comp-async--fallback file reason))
                    (`(failed ,reason) (nelisp-comp-async--fallback file reason t))
                    (_
                     (nelisp-comp-async--fallback
                      file (nelisp-comp-async--exit-diagnostic process stderr))
                     (nelisp-comp-async--report-output process buffer stderr))))
              (error (nelisp-comp-async--fallback file (error-message-string err))))
            (run-hook-with-args 'native-comp-async-cu-done-functions file))
        (nelisp-comp-async--cleanup directory buffer stderr)
        (nelisp-comp-async--schedule)))))

(defun nelisp-comp-async--report-output (process buffer stderr)
  ;; GNU's scanner expects both streams in the process buffer. Keep them
  ;; separate until the sentinel so launch diagnostics can quote stderr.
  (with-current-buffer buffer
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert-buffer-substring stderr))
  (comp--accept-and-process-async-output process))

(defun nelisp-comp-async--shutdown ()
  (setq nelisp-comp-async--stopping t)
  (when nelisp-comp-async--timer (cancel-timer nelisp-comp-async--timer))
  (maphash (lambda (process job)
             (set-process-sentinel process #'ignore)
             (when (process-live-p process) (delete-process process))
             (apply #'nelisp-comp-async--cleanup (cddr job)))
           nelisp-comp-async--workers)
  (clrhash nelisp-comp-async--workers))

(defun nelisp-comp-async--start (file load)
  (let ((source (expand-file-name file))
        directory buffer stderr process)
    (unwind-protect
        (progn
          (setq directory (make-temp-file "nelisp-comp-worker-" t))
          (setq buffer (generate-new-buffer " *nelisp-native-worker*")
                stderr (generate-new-buffer " *nelisp-native-worker-stderr*"))
          (let ((default-directory invocation-directory))
            ;; The generic process facade can fall back to a synchronous
            ;; call. Async native compilation must never take that route.
            (setq process (emacs-process--native-start
                           "nelisp-native-compile" buffer
                           (nelisp-comp-async--command source load directory)
                           nil #'nelisp-comp-async--done nil stderr)))
          (unless process (error "Native asynchronous process start is unavailable"))
          ;; Lower the child's priority during startup as well as compilation.
          (when (or (eq system-type 'darwin)
                    (and (eq system-type 'gnu/linux)
                         (string-prefix-p "x86_64" system-configuration)))
            (syscall-direct 141 0 (process-id process) 10 0 0 0))
          (set-process-query-on-exit-flag process nil)
          (puthash file process comp-async-compilations)
          (puthash process (list file load directory buffer stderr)
                   nelisp-comp-async--workers)
          (nelisp-comp-async--log file "compiling"))
      (unless process
        (when directory (nelisp-comp-async--cleanup directory buffer stderr))))))

(defun nelisp-comp-async--step ()
  (setq nelisp-comp-async--timer nil)
  (let ((max-jobs (max 1 (comp--effective-async-max-jobs))))
    (when comp-files-queue
      (add-hook 'kill-emacs-hook #'nelisp-comp-async--shutdown))
    (when (and comp-files-queue (< (hash-table-count nelisp-comp-async--workers) max-jobs))
      (pcase-let ((`(,file . ,load) (pop comp-files-queue)))
        (condition-case err
            (nelisp-comp-async--start file load)
          (error
           (nelisp-comp-async--take-deferred file)
           (nelisp-comp-async--fallback file (error-message-string err))
           (run-hook-with-args 'native-comp-async-cu-done-functions file)))))
    (when (and comp-files-queue (< (hash-table-count nelisp-comp-async--workers) max-jobs))
      (nelisp-comp-async--schedule))
    (unless (or comp-files-queue (> (hash-table-count nelisp-comp-async--workers) 0))
      (run-hooks 'native-comp-async-all-done-hook))))

(defun nelisp-comp-async--enqueue (enqueue files &optional recursively load selector)
  "Use GNU's selection and queue with child NeLisp workers."
  (require 'nelisp-comp)
  (let ((output-name (symbol-function 'comp-el-to-eln-filename))
        (skip (symbol-function 'native--compile-async-skip-p)))
    (when (functionp selector)
      (let ((select selector))
        (setq selector
              (lambda (file)
                ;; A caller's predicate can use the public filename API.
                (cl-letf (((symbol-function 'comp-el-to-eln-filename) output-name))
                  (funcall select file))))))
    (cl-letf (((symbol-function 'comp--run-async-workers)
               #'nelisp-comp-async--schedule)
              ((symbol-function 'native--compile-async-skip-p)
               (lambda (file load predicate)
                 (or (funcall skip file load predicate)
                     (gethash (expand-file-name file) comp-no-native-file-h)
                     ;; Late loading still uses the deferred leaf registrar.
                     (and (eq load 'late)
                          (nelisp-comp-async--skip-unsupported file)))))
              ((symbol-function 'comp-el-to-eln-filename)
               (lambda (file)
                 ;; Let GNU create and check the directory before enqueueing.
                 ;; The worker resolves and checks the exact output file.
                 (if (file-readable-p file)
                     (file-name-as-directory
                      (emacs-cc-comp-1--output-directory file nil))
                   (funcall output-name file)))))
      (funcall enqueue files recursively load selector))))

(when (fboundp 'nelisp--native-subr-create)
  (let ((enqueue (symbol-function 'native--compile-async)))
    (defalias 'native--compile-async
      (lambda (files &optional recursively load selector)
        (nelisp-comp-async--enqueue enqueue files recursively load selector)))))
