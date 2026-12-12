;;; par-process-wait.el --- process wait and callback parity -*- lexical-binding: t; -*-

(defvar par-process-wait--local nil)

(defun par-process-wait--normal-exit-row ()
  "Capture the ordinary finished sentinel event and exit status."
  (let* ((events nil)
         (process
         (make-process
          :name "par-process-wait-finished" :buffer nil :noquery t
          :command (list "/bin/sh" "-c" "printf 'done\\n'")
          :connection-type 'pipe
          :sentinel (lambda (proc event)
                      (push (list (process-status proc)
                                  (process-exit-status proc) event)
                            events)))))
    (unwind-protect
        (let ((deadline (+ (float-time) 3)))
          (while (and (null events) (< (float-time) deadline))
            (accept-process-output process 0.02))
          (unless events (error "Normal process sentinel timed out"))
          (let ((result (list (process-status process)
                              (process-exit-status process)
                              (nreverse events))))
            (unless (equal result
                           (list 'exit 0
                                 (list (list 'exit 0 "finished\n"))))
              (error "Normal process event mismatch: %S" result))
            result))
      (ignore-errors (delete-process process)))))

(defun par-process-wait--timeout-row ()
  "Check a finite process-specific wait while the child is handshaking."
  (let* ((output "")
         (process
         (make-process
          :name "par-process-wait-timeout" :buffer nil :noquery t
          :command (list "/bin/sh" "-c"
                         "printf 'ready\\n'; IFS= read -r cue; printf 'done\\n'")
          :connection-type 'pipe
          :filter (lambda (_proc chunk) (setq output (concat output chunk))))))
    (unwind-protect
        (progn
          (let ((deadline (+ (float-time) 3)))
            (while (and (not (string= output "ready\n"))
                        (< (float-time) deadline))
              (accept-process-output process 0.02)))
          (unless (string= output "ready\n")
            (error "Timeout-row child failed to reach handshake: %S" output))
          (let ((wait-result (accept-process-output process 0.04)))
            (let ((result (list wait-result output (process-status process))))
              (unless (equal result (list nil "ready\n" 'run))
                (error "Finite wait mismatch: %S" result))
              (process-send-string process "continue\n")
              (let ((deadline (+ (float-time) 3)))
                (while (and (not (string= output "ready\ndone\n"))
                            (< (float-time) deadline))
                  (accept-process-output process 0.02)))
              (unless (string= output "ready\ndone\n")
                (error "Timeout-row child failed to finish: %S" output))
              result)))
      (ignore-errors (delete-process process)))))

(defun par-process-wait--just-this-one-row ()
  "Check timer dispatch for t and integer JUST-THIS-ONE values."
  (let ((output "") (timer-fired nil) timer process)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "par-process-wait-just-one" :buffer nil :noquery t
                 :command (list "/bin/sh" "-c"
                                "printf 'ready\\n'; IFS= read -r cue; printf 'done\\n'")
                 :connection-type 'pipe
                 :filter (lambda (_proc chunk)
                           (setq output (concat output chunk)))))
          (let ((deadline (+ (float-time) 3)))
            (while (and (not (string= output "ready\n"))
                        (< (float-time) deadline))
              (accept-process-output process 0.02)))
          (unless (string= output "ready\n")
            (error "Just-one child failed to reach handshake"))
          (setq timer (run-at-time 0 nil (lambda () (setq timer-fired t))))
          (accept-process-output process 0.04 nil t)
          (let ((t-ran (and timer-fired t)))
            (setq timer-fired nil
                  timer (run-at-time 0 nil (lambda () (setq timer-fired t))))
            (accept-process-output process 0.04 nil 1)
            (let ((integer-suppressed (not timer-fired)))
              (accept-process-output nil 0.02)
              (let ((result (list t-ran integer-suppressed
                                  (and timer-fired t)
                                  (process-status process) output)))
                (unless (equal result (list t t t 'run "ready\n"))
                  (error "JUST-THIS-ONE/timer mismatch: %S" result))
                result)))
          )
      (when (timerp timer) (cancel-timer timer))
      (when process (ignore-errors (delete-process process))))))

(defun par-process-wait--redefinition-row ()
  "Check callback symbol redefinition and buffer-local callback state."
  (let ((buffer (generate-new-buffer " *par-process-wait-local*"))
        (calls nil) (sentinel-state nil) process)
    (unwind-protect
        (progn
          (fset 'par-process-wait--callback
                (lambda (_proc chunk)
                  (push (list 'old chunk) calls)
                  (with-current-buffer (process-buffer _proc)
                    (setq-local par-process-wait--local
                                (concat (or par-process-wait--local "") chunk))))
                )
          (setq process
                (make-process
                 :name "par-process-wait-redefinition" :buffer buffer :noquery t
                 :command (list "/bin/sh" "-c"
                                "printf 'ready\\n'; IFS= read -r cue; printf 'next\\n'")
                 :connection-type 'pipe
                 :filter 'par-process-wait--callback
                 :sentinel (lambda (proc event)
                             (when (memq (process-status proc) '(exit signal))
                               (setq sentinel-state
                                     (list event
                                           (with-current-buffer
                                               (process-buffer proc)
                                             par-process-wait--local)))))))
          (let ((deadline (+ (float-time) 3)))
            (while (and (not (string= (with-current-buffer buffer
                                        (or par-process-wait--local ""))
                                      "ready\n"))
                        (< (float-time) deadline))
              (accept-process-output process 0.02)))
          (unless (string= (with-current-buffer buffer par-process-wait--local)
                           "ready\n")
            (error "Redefinition child failed first handshake"))
          (fset 'par-process-wait--callback
                (lambda (_proc chunk)
                  (push (list 'new chunk) calls)
                  (with-current-buffer (process-buffer _proc)
                    (setq-local par-process-wait--local
                                (concat par-process-wait--local chunk)))))
          (process-send-string process "continue\n")
          (let ((deadline (+ (float-time) 3)))
            (while (and (null sentinel-state) (< (float-time) deadline))
              (accept-process-output process 0.02)))
          (unless sentinel-state (error "Redefinition sentinel timed out"))
          (let ((result (list (nreverse calls) sentinel-state
                              (process-exit-status process))))
            (unless (equal result
                           (list (list (list 'old "ready\n")
                                       (list 'new "next\n"))
                                 (list "finished\n" "ready\nnext\n") 0))
              (error "Redefinition/buffer-local mismatch: %S" result))
            result))
      (when (and process (process-live-p process))
        (ignore-errors (delete-process process)))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (fmakunbound 'par-process-wait--callback))))

(defun par-process-wait--adaptive-binding-row ()
  "Check dynamic process-adaptive-read-buffering during process creation."
  (let ((process-adaptive-read-buffering 'par-process-wait-marker)
        (observed nil))
    (let ((process (make-process
                    :name "par-process-wait-adaptive" :buffer nil :noquery t
                    :command (list "/bin/sh" "-c" "exit 0")
                    :connection-type 'pipe
                    :sentinel (lambda (_proc _event)
                                (setq observed process-adaptive-read-buffering)))))
      (unwind-protect
          (progn
            (let ((deadline (+ (float-time) 3)))
              (while (and (null observed) (< (float-time) deadline))
                (accept-process-output process 0.02)))
            ;; The sentinel executes in this dynamic scope, proving that the
            ;; dynamically bound value is visible to process callbacks.
            (unless (eq observed 'par-process-wait-marker)
              (error "Dynamic adaptive-buffering binding mismatch: %S" observed))
            (list observed (default-value 'process-adaptive-read-buffering)))
        (ignore-errors (delete-process process))))))

(defun par-process-wait--single-line (value)
  "Replace strings recursively with character lists for a single-line row."
  (cond ((stringp value) (string-to-list value))
        ((consp value) (mapcar #'par-process-wait--single-line value))
        (t value)))

(prin1 (par-process-wait--single-line
        (list (par-process-wait--normal-exit-row)
              (par-process-wait--timeout-row)
              (par-process-wait--just-this-one-row)
              (par-process-wait--redefinition-row)
              (par-process-wait--adaptive-binding-row))))
(terpri)
