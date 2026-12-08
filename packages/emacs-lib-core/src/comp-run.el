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
  (puthash file reason comp-no-native-file-h)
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
         (form `(progn
                  (when (fboundp 'nemacs-runtime-dump-reinit)
                    (nemacs-runtime-dump-reinit))
                  (setq load-path ',load-path)
                  (require 'nelisp-comp-async-worker)
                  (nelisp-comp-async-worker ,source ',load ,directory
                                            ',native-comp-eln-load-path
                                            ,native-comp-always-compile))))
    (unless binary (error "Cannot locate the current NeLisp executable"))
    (append (list binary)
            (when dump
              (list "--cold-load-from"
                    (expand-file-name dump (nelisp--syscall-readlink "/proc/self/cwd"))))
            (list "--eval" (prin1-to-string form)))))

(defun nelisp-comp-async--cleanup (directory buffer)
  (when (buffer-live-p buffer) (kill-buffer buffer))
  (when (file-directory-p directory) (delete-directory directory t)))

(defun nelisp-comp-async--done (process _event)
  (when-let ((job (and (not (process-live-p process))
                      (gethash process nelisp-comp-async--workers))))
    (pcase-let ((`(,file ,load ,directory ,buffer) job))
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
                     (remhash file comp-no-native-file-h)
                     (nelisp-comp-async--log
                      file (format "%s %s"
                                   (if (eq status 'compiled) "compiled to" "using cached")
                                   output))
                     (comp--accept-and-process-async-output process)
                     (when (and load output)
                       (require 'emacs-cc-comp-2)
                       (native-elisp-load output (eq load 'late))))
                    (`(fallback ,reason) (nelisp-comp-async--fallback file reason))
                    (`(failed ,reason) (nelisp-comp-async--fallback file reason t))
                    (_
                     (nelisp-comp-async--fallback
                      file (if (and (buffer-live-p buffer) (> (buffer-size buffer) 0))
                               (with-current-buffer buffer (buffer-string))
                             (format "worker exited with status %s and no result"
                                     (process-exit-status process)))
                      t))))
              (error (nelisp-comp-async--fallback file (error-message-string err))))
            (run-hook-with-args 'native-comp-async-cu-done-functions file))
        (nelisp-comp-async--cleanup directory buffer)
        (nelisp-comp-async--schedule)))))

(defun nelisp-comp-async--shutdown ()
  (setq nelisp-comp-async--stopping t)
  (when nelisp-comp-async--timer (cancel-timer nelisp-comp-async--timer))
  (maphash (lambda (process job)
             (set-process-sentinel process #'ignore)
             (when (process-live-p process) (delete-process process))
             (nelisp-comp-async--cleanup (nth 2 job) (nth 3 job)))
           nelisp-comp-async--workers)
  (clrhash nelisp-comp-async--workers))

(defun nelisp-comp-async--start (file load)
  (let ((source (expand-file-name file))
        directory buffer process)
    (unwind-protect
        (progn
          (let ((cache (file-name-directory (nelisp--native-probe-stamp))))
            (make-directory cache t)
            (setq directory (make-temp-file (expand-file-name ".worker-" cache) t)))
          (setq buffer (generate-new-buffer " *nelisp-native-worker*"))
          (let ((default-directory invocation-directory))
            ;; The generic process facade can fall back to a synchronous
            ;; call. Async native compilation must never take that route.
            (setq process (emacs-process--native-start
                           "nelisp-native-compile" buffer
                           (nelisp-comp-async--command source load directory)
                           nil #'nelisp-comp-async--done)))
          (unless process (error "Native asynchronous process start is unavailable"))
          (set-process-query-on-exit-flag process nil)
          (puthash file process comp-async-compilations)
          (puthash process (list file load directory buffer) nelisp-comp-async--workers)
          (nelisp-comp-async--log file "compiling"))
      (unless process
        (when directory (nelisp-comp-async--cleanup directory buffer))))))

(defun nelisp-comp-async--step ()
  (setq nelisp-comp-async--timer nil)
  (let ((max-jobs (if (native-comp-available-p)
                      (max 1 (comp--effective-async-max-jobs))
                    1)))
    (when comp-files-queue
      (add-hook 'kill-emacs-hook #'nelisp-comp-async--shutdown))
    (when (and comp-files-queue (< (hash-table-count nelisp-comp-async--workers) max-jobs))
      (pcase-let ((`(,file . ,load) (pop comp-files-queue)))
        (condition-case err
            (nelisp-comp-async--start file load)
          (error
           (nelisp-comp-async--fallback file (error-message-string err))
           (run-hook-with-args 'native-comp-async-cu-done-functions file)))))
    (when (and comp-files-queue (< (hash-table-count nelisp-comp-async--workers) max-jobs))
      (nelisp-comp-async--schedule))
    (unless (or comp-files-queue (> (hash-table-count nelisp-comp-async--workers) 0))
      (run-hooks 'native-comp-async-all-done-hook))))

(defun nelisp-comp-async--enqueue (enqueue files &optional recursively load selector)
  "Use GNU's selection and queue with child NeLisp workers."
  (require 'emacs-cc-comp-1)
  (let ((output-name (symbol-function 'comp-el-to-eln-filename)))
    (when (functionp selector)
      (let ((select selector))
        (setq selector
              (lambda (file)
                ;; A caller's predicate can use the public filename API.
                (cl-letf (((symbol-function 'comp-el-to-eln-filename) output-name))
                  (funcall select file))))))
    (cl-letf (((symbol-function 'comp--run-async-workers)
               #'nelisp-comp-async--schedule)
              ;; Selection can enqueue fallbacks even when the probe failed.
              ((symbol-function 'comp-ensure-native-compiler) #'ignore)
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
  (advice-add 'native--compile-async :around #'nelisp-comp-async--enqueue))
