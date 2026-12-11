;;; par-process-read-events.el --- process output and terminal event parity -*- lexical-binding: t; -*-

(defvar par-process-read-events--buffer-local nil)

(defun par-process-read-events--retirement-row (delete-exited)
  "Check registry retirement while retaining status and buffer access."
  (let* ((buffer (generate-new-buffer " *par-process-retirement*"))
         (observed nil)
         (delete-exited-processes delete-exited)
         (process
          (make-process
           :name "par-process-retirement"
           :buffer buffer
           :command (list "/bin/sh" "-c" "exit 0")
           :connection-type 'pipe :noquery t
           :sentinel
           (lambda (proc _event)
             (setq observed
                   (list (process-status proc)
                         (eq (process-buffer proc) buffer)
                         (and (memq proc (process-list)) t)
                         (eq (get-buffer-process buffer) proc)
                         (with-current-buffer buffer
                           (setq-local par-process-read-events--buffer-local 'sentinel))))))))
    (unwind-protect
        (progn
          (let ((deadline (+ (float-time) 3)))
            (while (and (null observed) (< (float-time) deadline))
              (accept-process-output process 0.02))
            (unless observed (error "Process retirement sentinel timed out")))
          (let ((result (list observed (process-status process)
                              (eq (process-buffer process) buffer)
                              (and (memq process (process-list)) t)
                              (eq (get-buffer-process buffer) process))))
            (unless (equal result
                           (if delete-exited
                               (list (list 'exit t nil nil 'sentinel)
                                     'exit t nil nil)
                             (list (list 'exit t t t 'sentinel)
                                   'exit t t t)))
              (error "Process retirement mismatch: %S" result))
            result))
      (ignore-errors (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun par-process-read-events--async-row ()
  "Return a process filter-replacement and terminal-sentinel contract row."
  (let* ((buffer (generate-new-buffer " *par-process-read-events*"))
         (first-chunks nil)
         (second-chunks nil)
         (events nil)
         (process
          (make-process
           :name "par-process-read-events"
           :buffer buffer
           :command
           (list "/bin/sh" "-c"
                 "printf 'first\\n'; IFS= read -r cue || exit 98; printf 'second\\n'; exit 7")
           :connection-type 'pipe
           :noquery t
           :filter
           (lambda (_process chunk)
             (push chunk first-chunks)
             (with-current-buffer buffer
               (setq-local par-process-read-events--buffer-local
                           (concat (or par-process-read-events--buffer-local "")
                                   chunk))))
           :sentinel
           (lambda (proc event)
             (push (list (process-status proc)
                         (process-exit-status proc)
                         event
                         (equal
                          (with-current-buffer buffer
                            par-process-read-events--buffer-local)
                          "first\nsecond\n"))
                   events)))))
    (unwind-protect
        (progn
          ;; The child blocks on stdin after its first write, so replacement
          ;; happens only after the complete initial output has been observed.
          (let ((deadline (+ (float-time) 3)))
            (while (and (not (equal (mapconcat #'identity
                                               (nreverse (copy-sequence first-chunks))
                                               "")
                                    "first\n"))
                        (< (float-time) deadline))
              (accept-process-output process 0.02))
            (unless (equal (mapconcat #'identity
                                      (nreverse (copy-sequence first-chunks))
                                      "")
                           "first\n")
              (error "Initial process output timed out")))
          (set-process-filter
           process
           (lambda (_process chunk)
             (push chunk second-chunks)
             (with-current-buffer buffer
               (setq-local par-process-read-events--buffer-local
                           (concat (or par-process-read-events--buffer-local "")
                                   chunk)))))
          (process-send-string process "go\n")
          (let ((deadline (+ (float-time) 3)))
            (while (and (null events) (< (float-time) deadline))
              (accept-process-output process 0.02))
            (unless events (error "Terminal process sentinel timed out")))
          (let ((first-output
                 (mapconcat #'identity (nreverse (copy-sequence first-chunks)) ""))
                (second-output
                 (mapconcat #'identity (nreverse (copy-sequence second-chunks)) ""))
                (terminal-events (nreverse (copy-sequence events))))
            (unless (and (equal first-output "first\n")
                         (equal second-output "second\n")
                         (= (length terminal-events) 1)
                         (equal (car terminal-events)
                                (list 'exit 7 "exited abnormally with code 7\n" t)))
              (error "Process output/event mismatch: %S"
                     (list first-output second-output terminal-events)))
            (list first-output second-output terminal-events)))
      (ignore-errors (delete-process process))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun par-process-read-events--descendant-row ()
  "Check that explicit and implicit pumping stop after a terminal sentinel."
  (let* ((release (make-temp-file "par-process-read-events-release-"))
         (started (make-temp-file "par-process-read-events-started-"))
         (first-output "")
         (replacement-output "")
         (events nil)
         (process nil))
    (delete-file release)
    (delete-file started)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "par-process-read-events-descendant"
                 :buffer nil
                 :command
                 (list "/bin/sh" "-c"
                       (format
                        "(while [ ! -e %s ]; do sleep 0.01; done; : > %s; printf 'later\\n') & printf 'first\\n'; exit 7"
                        (shell-quote-argument release)
                        (shell-quote-argument started)))
                 :connection-type 'pipe
                 :noquery t
                 :filter (lambda (_process chunk)
                           (setq first-output (concat first-output chunk)))
                 :sentinel (lambda (proc event)
                             (push (list (process-status proc)
                                         (process-exit-status proc)
                                         event
                                         (equal first-output "first\n"))
                                   events))))
          (let ((deadline (+ (float-time) 3)))
            (while (and (or (not (equal first-output "first\n"))
                            (null events))
                        (< (float-time) deadline))
              (accept-process-output process 0.02))
            (unless (and (equal first-output "first\n") events)
              (error "Initial child output/sentinel timed out")))
          (set-process-filter
           process
           (lambda (_process chunk)
             (setq replacement-output (concat replacement-output chunk))))
          ;; The descendant waits for this marker until the terminal event and
          ;; replacement filter have both been observed.
          (with-temp-file release (insert "release\n"))
          (let ((deadline (+ (float-time) 3)))
            (while (and (not (file-exists-p started))
                        (< (float-time) deadline))
              (call-process "/bin/sleep" nil nil nil "0.01"))
            (unless (file-exists-p started)
              (error "Grandchild release marker timed out")))
          ;; Give the released descendant time to attempt the write without
          ;; pumping process events before the explicit just-this-one check.
          (call-process "/bin/sleep" nil nil nil "0.05")
          (accept-process-output process 0.05 nil t)
          (accept-process-output nil 0.05)
          (let ((result
                 (list (process-status process)
                       (process-exit-status process)
                       first-output replacement-output (nreverse events))))
            (unless (equal result
                           (list 'exit 7 "first\n" ""
                                 (list (list 'exit 7 "exited abnormally with code 7\n" t))))
              (error "Descendant output was pumped after terminal event: %S"
                     result))
            result))
      (when (and process (process-live-p process))
        (ignore-errors (delete-process process)))
      (when (file-exists-p release) (delete-file release))
      (when (file-exists-p started) (delete-file started)))))

(defun par-process-read-events--stderr-row ()
  "Return stdout and separated stderr as observed at the terminal sentinel."
  (let* ((stdout (generate-new-buffer " *par-process-read-events-stdout*"))
         (stderr (generate-new-buffer " *par-process-read-events-stderr*"))
         (sentinel-state nil)
         (process
          (make-process
           :name "par-process-read-events-stderr"
           :buffer stdout
           :stderr stderr
           :command (list "/bin/sh" "-c"
                          "printf 'stdout\\n'; printf 'stderr\\n' >&2; exit 7")
           :connection-type 'pipe
           :noquery t
           :sentinel
           (lambda (proc event)
             (setq sentinel-state
                   (list (process-status proc)
                         (process-exit-status proc)
                         event
                         (with-current-buffer stdout (buffer-string))
                         (with-current-buffer stderr
                           (and (string-prefix-p "stderr\n" (buffer-string))
                                "stderr\n"))))))))
    (unwind-protect
        (progn
          (let ((deadline (+ (float-time) 3)))
            (while (and (null sentinel-state) (< (float-time) deadline))
              ;; GNU represents separate stderr as an associated process.
              (accept-process-output nil 0.02))
            (unless sentinel-state
              (error "Separated-stderr sentinel timed out: status=%S"
                     (process-status process))))
          (let* ((stderr-text (with-current-buffer stderr (buffer-string)))
                 (stderr-output
                  (and (string-prefix-p "stderr\n" stderr-text)
                       "stderr\n"))
                 (result
                  (list (process-status process)
                        (process-exit-status process)
                        (with-current-buffer stdout (buffer-string))
                        stderr-output sentinel-state)))
            (unless (equal result
                           (list 'exit 7 "stdout\n" "stderr\n"
                                 (list 'exit 7 "exited abnormally with code 7\n"
                                       "stdout\n" "stderr\n")))
              (error "Separated stderr/output mismatch: %S" result))
            result))
      (ignore-errors (delete-process process))
      (when (buffer-live-p stdout) (kill-buffer stdout))
      (when (buffer-live-p stderr) (kill-buffer stderr)))))

(defun par-process-read-events--sync-row ()
  "Return synchronous child output and nonzero status."
  (with-temp-buffer
    (let ((status (call-process "/bin/sh" nil t nil "-c"
                                "printf 'sync\\n'; exit 7")))
      (list status (buffer-string)))))

(defun par-process-read-events--single-line (value)
  "Replace strings recursively with character lists for a single-line row."
  (cond ((stringp value) (string-to-list value))
        ((consp value) (mapcar #'par-process-read-events--single-line value))
        (t value)))

(prin1 (par-process-read-events--single-line
        (list 'async (par-process-read-events--async-row)
              'retirement (par-process-read-events--retirement-row t)
              'retirement-negative-control (par-process-read-events--retirement-row nil)
              'descendant (par-process-read-events--descendant-row)
              'stderr (par-process-read-events--stderr-row)
              'sync (par-process-read-events--sync-row))))
(terpri)
