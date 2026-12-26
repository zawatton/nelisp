;;; par-silent-child-wait.el --- Untimed wait after a synchronous child -*- lexical-binding: t; -*-

;; A synchronous child with a changed environment, then a chain of children
;; that print nothing, each started by the previous one's sentinel, waited for
;; with `accept-process-output' and no timeout, as `vc-dir-status-files' does.

(let ((process-environment (cons "PAR_SILENT=1" process-environment))
      (done 0))
  (prin1 (call-process "/bin/sh" nil nil nil "-c" "exit 0"))
  (terpri)
  (with-temp-buffer
    (let ((buffer (current-buffer)) start)
      (setq start (lambda ()
                    (let ((process (start-process "par-silent" buffer "true")))
                      (set-process-sentinel
                       process (lambda (_ _)
                                 (setq done (1+ done))
                                 (when (< done 3) (funcall start)))))))
      (funcall start)
      (while (< done 3) (accept-process-output))
      (prin1 done)
      (terpri)
      ;; And the wait itself returns when nothing is left to report.
      (prin1 (accept-process-output))
      (terpri))))
