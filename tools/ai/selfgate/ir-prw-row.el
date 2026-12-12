;;; ir-prw-row.el --- Process wait and finished-sentinel workload -*- lexical-binding: t; -*-

(defun selfgate-prw (iterations)
  "Wait for delayed child output and completion ITERATIONS times."
  (dotimes (_ iterations)
    (let* ((output "")
           (sentinel-event nil)
           (process
            (make-process
             :name "selfgate-prw"
             :buffer nil
             :command (list "/bin/sh" "-c"
                            "sleep 0.04; printf 'prw-ready\\n'")
             :connection-type 'pipe
             :noquery t
             :filter (lambda (_process chunk)
                       (setq output (concat output chunk)))
             :sentinel (lambda (_process event)
                         (setq sentinel-event event)))))
      (unwind-protect
          (let ((deadline (+ (float-time) 3)))
            (while (and (null sentinel-event)
                        (< (float-time) deadline))
              ;; Integer JUST-THIS-ONE restricts the wait and suppresses
              ;; timers while still pumping this process's filter/sentinel.
              (accept-process-output process 0.02 nil 1))
            (unless (and (eq (process-status process) 'exit)
                         (= (process-exit-status process) 0)
                         (equal output "prw-ready\n")
                         (equal sentinel-event "finished\n"))
              (error "Process wait row mismatch: status=%S exit=%S output=%S event=%S"
                     (process-status process) (process-exit-status process)
                     output sentinel-event)))
        (ignore-errors (delete-process process)))))
  (princ "IR-ROW-COMPLETE\n"))
