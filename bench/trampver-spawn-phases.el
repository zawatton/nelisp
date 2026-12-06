;;; trampver-spawn-phases.el --- Profile a pipe subprocess through exit -*- lexical-binding: t; -*-

;; In a fresh batch runtime, load after dump reinit on NeLisp. Set
;; TRAMPVER_PHASES=1 for inclusive provider timings, TRAMPVER_FORK=1 to
;; use NeLisp's Lisp-syscall fork fallback, or TRAMPVER_OUTPUT=1 for a
;; child that emits one chunk rather than /usr/bin/true. Set TRAMPVER_DELAY
;; (seconds) to run /usr/bin/sleep and TRAMPVER_WAIT for the accept timeout.
;; Set TRAMPVER_TIMER to measure a timer due during a delayed child run.

(let* ((count (string-to-number (or (getenv "TRAMPVER_COUNT") "100")))
       (output (getenv "TRAMPVER_OUTPUT"))
       (delay (getenv "TRAMPVER_DELAY"))
       (timeout (string-to-number (or (getenv "TRAMPVER_WAIT") "0.01")))
       (timer-delay (getenv "TRAMPVER_TIMER"))
       (command (cond (output '("/bin/sh" "-c" "printf x"))
                      (delay (list "/usr/bin/sleep" delay))
                      (t '("/usr/bin/true"))))
       (providers '(emacs-process-make-process
                    emacs-process--native-start
                    emacs-process-posix-spawn-pipe
                    emacs-process-posix--pipe-envp
                    emacs-process-posix--libc-pipe
                    emacs-process-builtins--initialize-command
                    emacs-command-loop-wait
                    emacs-process-dispatch-pending
                    emacs-process--native-poll-event
                    emacs-process--native-drain-output
                    emacs-process--native-drain-stderr
                    emacs-process--native-maybe-fire-sentinel
                    emacs-process-wait-fds))
       (stats (make-hash-table :test 'eq))
       saved
       (setup 0.0) (wait 0.0) (filter 0.0) (sentinel 0.0) (cleanup 0.0)
       (bytes 0) (exits 0) (waits 0) timer-samples)
  (unwind-protect
      (progn
        (when (getenv "TRAMPVER_FORK")
          (unless (fboundp 'emacs-process-posix--libc-pipe)
            (error "The fork control requires NeLisp"))
          (push (cons 'emacs-process-posix--libc-pipe
                      (symbol-function 'emacs-process-posix--libc-pipe))
                saved)
          (fset 'emacs-process-posix--libc-pipe #'ignore))
        (when (getenv "TRAMPVER_PHASES")
          (dolist (name providers)
            (when (fboundp name)
              (let ((original (symbol-function name)))
                (push (cons name original) saved)
                (fset name
                      (lambda (&rest args)
                        (let* ((start (float-time))
                               (result (apply original args))
                               (elapsed (- (float-time) start))
                               (old (gethash name stats '(0 . 0.0))))
                          (puthash name (cons (1+ (car old)) (+ elapsed (cdr old))) stats)
                          result)))))))
        (when (getenv "TRAMPVER_TRACE") (message "TRAMPVER-START"))
        (dotimes (_ count)
          (let ((done nil) (start (float-time)))
            (let (timer
                  (process
                   (make-process
                    :name "trampver-phase" :command command :connection-type 'pipe
                    :noquery t
                    :filter (lambda (_child text)
                              (let ((start (float-time)))
                                (setq bytes (+ bytes (length text))
                                      filter (+ filter (- (float-time) start)))))
                    :sentinel (lambda (_child _event)
                                (let ((start (float-time)))
                                  (setq done t exits (1+ exits)
                                        sentinel (+ sentinel (- (float-time) start))))))))
              (setq setup (+ setup (- (float-time) start)))
              (unwind-protect
                  (progn
                    (setq start (float-time))
                    (when timer-delay
                      (let ((scheduled start))
                        (setq timer (run-at-time
                                     (string-to-number timer-delay) nil
                                     (lambda ()
                                       (push (* 1000 (- (float-time) scheduled))
                                             timer-samples))))))
                    (let ((deadline (+ start 5)))
                      (while (and (not done) (< (float-time) deadline))
                        (setq waits (1+ waits))
                        (accept-process-output process timeout)))
                    (setq wait (+ wait (- (float-time) start)))
                    (unless (and done (= 0 (process-exit-status process)))
                      (error "Child did not complete successfully")))
                (when timer (cancel-timer timer))
                (setq start (float-time))
                (delete-process process)
                (setq cleanup (+ cleanup (- (float-time) start)))))))
        (when (getenv "TRAMPVER_TRACE") (message "TRAMPVER-END")))
    (dolist (entry saved) (fset (car entry) (cdr entry))))
  (unless (and (= exits count) (= bytes (if output count 0)))
    (error "Unexpected callback counts"))
  (when timer-delay
    (princ (format "timer_ms %S\n" (nreverse timer-samples))))
  (let ((scale (/ 1000.0 count)))
    (princ (format "public_ms_per_child start=%.4f wait=%.4f cleanup=%.4f filter=%.4f sentinel=%.4f waits=%d exits=%d bytes=%d\n"
                   (* scale setup) (* scale wait) (* scale cleanup)
                   (* scale filter) (* scale sentinel) waits exits bytes))
    (dolist (name providers)
      (let ((entry (gethash name stats)))
        (when entry
          (princ (format "inclusive_ms_per_child %s %.4f calls=%d\n"
                         name (* scale (cdr entry)) (car entry))))))))
