;;; par-process-adaptive.el --- adaptive process output parity -*- lexical-binding: t; -*-

(defvar par-process-adaptive--output nil)

(defun par-process-adaptive--wait-for (process predicate timeout)
  (let ((deadline (+ (float-time) timeout)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output process 0.02))))

(defun par-process-adaptive--burst (mode)
  "Run a marker/ack burst under adaptive MODE and return its timing."
  (let ((process-adaptive-read-buffering mode)
        (par-process-adaptive--output "") process start elapsed wait-result first-output)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "par-adaptive-general" :buffer nil :noquery t
                 :command (list "/bin/sh" "-c"
                                "printf a; IFS= read -r cue; sleep .005; printf b; sleep .1")
                 :connection-type 'pipe
                 :filter (lambda (_process chunk)
                           (setq par-process-adaptive--output
                                 (concat par-process-adaptive--output chunk))
                           (when (string= par-process-adaptive--output "a")
                             (process-send-string process "go\n")))))
          ;; GNU snapshots the mode during creation.
          (setq process-adaptive-read-buffering nil)
          (setq start (float-time)
                wait-result (accept-process-output nil 0.2)
                first-output par-process-adaptive--output)
          ;; A non-adaptive accept may return as soon as the first byte arrives.
          ;; Let the control collect the second byte in a bounded follow-up wait.
          (when (and (null mode) (not (string= first-output "ab")))
            (let ((deadline (+ start 0.2)))
              (while (and (not (string= par-process-adaptive--output "ab"))
                          (< (float-time) deadline))
                (accept-process-output nil 0.02))))
          (setq elapsed (- (float-time) start))
          (list wait-result first-output par-process-adaptive--output elapsed))
      (when process (ignore-errors (delete-process process))))))

(defun par-process-adaptive--general-defer-row ()
  "A general wait delays small reads compared with the nil fast path."
  (let ((control (par-process-adaptive--burst nil))
        (adaptive (par-process-adaptive--burst 'enabled)))
    (unless (and (nth 0 control) (equal (nth 2 control) "ab")
                 (nth 0 adaptive) (equal (nth 1 adaptive) "ab")
                 (equal (nth 2 adaptive) "ab")
                 (> (- (nth 3 adaptive) (nth 3 control)) 0.02))
      (error "General adaptive coalescing mismatch: %S %S" control adaptive))
    (list (list (nth 0 control) (nth 2 control))
          (list (nth 0 adaptive) (nth 1 adaptive) (nth 2 adaptive)))))

(defun par-process-adaptive--targeted-bypass-row ()
  "Specific-process waits bypass deferred reads while updating the delay."
  (let ((process-adaptive-read-buffering 'enabled)
        (par-process-adaptive--output "") process)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "par-adaptive-targeted" :buffer nil :noquery t
                 :command (list "/bin/sh" "-c"
                                "printf a; IFS= read -r x; printf b; IFS= read -r x; printf c; IFS= read -r x; printf d; IFS= read -r x; sleep .005; printf e; sleep .1")
                 :connection-type 'pipe
                 :filter (lambda (_process chunk)
                           (setq par-process-adaptive--output
                                 (concat par-process-adaptive--output chunk)))))
          (setq process-adaptive-read-buffering nil)
          (let ((expected "a"))
            (dotimes (_ 4)
              (par-process-adaptive--wait-for
               process (lambda () (string= par-process-adaptive--output expected)) 2)
              (unless (string= par-process-adaptive--output expected)
                (error "Targeted adaptive child stalled at %S" expected))
              (process-send-string process "go\n")
              (setq expected (concat expected (string (1+ (aref expected (1- (length expected)))))))))
          (let ((wait-result (accept-process-output process 0.04)))
            (unless (and wait-result
                         (string= par-process-adaptive--output "abcde"))
            (error "Targeted wait did not bypass adaptive defer"))
            (list wait-result par-process-adaptive--output
                  (process-status process))))
      (when process (ignore-errors (delete-process process))))))

(defun par-process-adaptive--write-reset-row ()
  "Mode t resets the pending adaptive defer after a process write."
  (let ((process-adaptive-read-buffering t)
        (par-process-adaptive--output "") process)
    (unwind-protect
        (progn
          (setq process
                (make-process
                 :name "par-adaptive-reset" :buffer nil :noquery t
                 :command (list "/bin/sh" "-c"
                                "printf a; IFS= read -r cue; sleep .005; printf b; sleep .1")
                 :connection-type 'pipe
                 :filter (lambda (_process chunk)
                           (setq par-process-adaptive--output
                                 (concat par-process-adaptive--output chunk)))))
          (setq process-adaptive-read-buffering nil)
          (par-process-adaptive--wait-for
           process (lambda () (string= par-process-adaptive--output "a")) 2)
          (unless (string= par-process-adaptive--output "a")
            (error "Adaptive reset child did not emit first byte"))
          (process-send-string process "go\n")
          (let ((wait-result (accept-process-output nil 0.01)))
            (unless (and wait-result (string= par-process-adaptive--output "ab"))
              (error "Mode t did not reset adaptive defer: %S / %S"
                     wait-result par-process-adaptive--output))
            (list wait-result par-process-adaptive--output)))
      (when process (ignore-errors (delete-process process))))))

(defun par-process-adaptive--exit-only-return-row ()
  "Status-only completion does not make accept-process-output return t."
  (let ((process (make-process
                  :name "par-adaptive-exit-only" :buffer nil :noquery t
                  :command (list "/bin/sh" "-c" "sleep .02; exit 0")
                  :connection-type 'pipe :sentinel #'ignore)))
    (unwind-protect
        (let ((result (list (accept-process-output process 1)
                            (process-status process)
                            (process-exit-status process))))
          (unless (equal result '(nil exit 0))
            (error "Exit-only return mismatch: %S" result))
          result)
      (ignore-errors (delete-process process)))))

(prin1 (list (par-process-adaptive--general-defer-row)
             (par-process-adaptive--targeted-bypass-row)
             (par-process-adaptive--write-reset-row)
             (par-process-adaptive--exit-only-return-row)))
(terpri)

;;; par-process-adaptive.el ends here
