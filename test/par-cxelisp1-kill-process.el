;;; -*- lexical-binding: t; -*-

(defun par-cxelisp1-kill-case (index connection-type pass-name current-group)
  (let* ((name (format "cxkill-%d" index))
         (process (make-process :name name :command '("/bin/sh" "-c" "sleep 30")
                                :connection-type connection-type :noquery t)))
    (unwind-protect
        (condition-case error-data
            (progn
              (kill-process (if pass-name name process) current-group)
              (let ((count 0))
                (while (and (process-live-p process) (< count 100))
                  (accept-process-output process 0.02)
                  (setq count (1+ count))))
              (list (process-status process) (process-exit-status process)))
          (error (list 'error error-data)))
      (when (process-live-p process)
        (ignore-errors (delete-process process))))))

(dolist (case '((pipe nil nil) (pipe nil t) (pipe t nil) (pipe t t)
                (pty nil nil) (pty t nil) (pty nil t) (pty t t)
                (nil nil nil) (nil nil t)))
  (let ((index (1+ (or (get 'par-cxelisp1-kill-case 'counter) 0))))
    (put 'par-cxelisp1-kill-case 'counter index)
    (condition-case error-data
        (prin1 (list 'kill-process index case
                     (par-cxelisp1-kill-case index (car case) (cadr case) (caddr case))))
      (error (prin1 (list 'kill-process index case 'error error-data))))
    (terpri)))
(let (log)
  (let ((process (make-process :name "cxkill-exact" :command '("sleep" "5")
                               :sentinel (lambda (_process message) (push message log)))))
    (condition-case error-data
        (progn
          (kill-process process)
          (let ((count 0))
            (while (and (process-live-p process) (< count 100))
              (accept-process-output process 0.02)
              (setq count (1+ count))))
          (prin1 (list 'kill-process-exact log (process-status process)
                       (process-exit-status process))))
      (error (prin1 (list 'kill-process-exact 'error error-data))))
    (terpri)
    (when (process-live-p process) (ignore-errors (delete-process process)))))
