;;; trampver-spawn-startup.el --- Public API subprocess startup workload -*- lexical-binding: t; -*-

;; Run in batch from the checkout, once per fresh runtime. The repository
;; must contain a tracked README.org. Set TRAMPVER_TRACE=1 to bracket a
;; syscall trace with START and END markers on stderr.

(defun trampver-spawn-startup--checker (command)
  (let (finished)
    (let ((process (make-process
                    :name "trampver-checker" :command command
                    :connection-type 'pipe :filter #'ignore :noquery t
                    :sentinel (lambda (child _event)
                                (unless (process-live-p child)
                                  (setq finished t)))))
          (deadline (+ (float-time) 5)))
      (unwind-protect
          (progn
            (while (and (not finished) (< (float-time) deadline))
              (accept-process-output process 0.05))
            (unless (and finished (zerop (process-exit-status process)))
              (error "Checker failed: %S" command)))
        (delete-process process)))))

(let ((default-directory (file-name-as-directory
                          (expand-file-name (or (getenv "TRAMPVER_CHECKOUT")
                                                default-directory)))))
  (unless (file-exists-p (expand-file-name "README.org"))
    (error "Run this benchmark in the NeLisp checkout"))
  (let ((fixture (make-temp-file "trampver-checker-" nil ".sh" "printf '%s\\n' ok\n"))
        (trace (getenv "TRAMPVER_TRACE")))
    (unwind-protect
        (progn
          (when trace (message "TRAMPVER-START"))
          (let ((file (expand-file-name "README.org"))
                (start (float-time))
                loaded queried probed checked)
            ;; Fresh VC startup and queries against an actual tracked file.
            (require 'vc)
            (setq loaded (float-time))
            (unless (eq (vc-backend file) 'Git) (error "Expected a Git checkout"))
            (vc-state file 'Git)
            (vc-working-revision file 'Git)
            (setq queried (float-time))
            ;; Checker discovery, including a miss, and two async checkers.
            (dolist (program '("git" "sh" "awk" "trampver-missing-checker"))
              (executable-find program))
            (setq probed (float-time))
            (trampver-spawn-startup--checker (list "sh" "-n" fixture))
            (trampver-spawn-startup--checker
             (list "awk" "END { exit (NR != 1) }" fixture))
            (setq checked (float-time))
            ;; Diff-hl-style repository root and worktree queries.
            (process-lines "git" "rev-parse" "--show-toplevel")
            (process-lines "git" "diff" "--no-ext-diff" "--no-color"
                           "--unified=0" "HEAD" "--" "README.org")
            (let ((end (float-time)))
              (princ (format "startup %.4f ms vc-load=%.4f vc-query=%.4f probes=%.4f checkers=%.4f diff=%.4f\n"
                             (* 1000 (- end start)) (* 1000 (- loaded start))
                             (* 1000 (- queried loaded)) (* 1000 (- probed queried))
                             (* 1000 (- checked probed)) (* 1000 (- end checked))))))
          (when trace (message "TRAMPVER-END")))
      (delete-file fixture))))
