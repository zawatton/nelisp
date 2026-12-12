;;; par-process-spawn-read-time.el --- Nested-cwd synchronous process timing -*- lexical-binding: t; -*-

(let* ((iterations 50)
       (expected "nested-ok")
       (directory
        (file-name-as-directory
         (make-temp-file "par-process-spawn-read-time-" t))))
  (unwind-protect
      (with-temp-buffer
        (setq default-directory directory)
        ;; Keep PWD caller-local and stale to exercise the same environment
        ;; snapshot as real callers that bind process-environment per buffer.
        (setq-local process-environment
                    (cons "PWD=/stale-par-process-spawn-read-time"
                          process-environment))
        (let ((started (float-time)))
          (dotimes (_ iterations)
            (erase-buffer)
            (let ((status
                   (call-process
                    "/bin/sh" nil t nil "-c"
                    "test \"$PWD\" = \"$1\" && test \"$(pwd)\" = \"$1\" && printf nested-ok"
                    "par-process-spawn-read-time"
                    (directory-file-name directory))))
              (unless (and (equal status 0)
                           (equal (buffer-string) expected))
                (error "Nested cwd capture mismatch: status=%S output=%S"
                       status (buffer-string)))))
          (princ
           (format "sync-cwd-read-time iterations=%d wall-ms/call=%.3f result=%s\n"
                   iterations
                   (/ (* 1000.0 (- (float-time) started)) iterations)
                   expected))))
    (delete-directory directory t)))
