;;; par-process-stderr-buffer.el --- :stderr buffer gives a process -*- lexical-binding: t; -*-
(setenv "LC_ALL" "C.UTF-8")
(setenv "TZ" "UTC0")
;; The shape of async.el's `async-start', here run from a timer.
(defvar par-err-done nil)
(defun par-err-start ()
  (let* ((out (generate-new-buffer "*o*"))
         (err (generate-new-buffer "*e*"))
         (proc (make-process :name "a" :buffer out :stderr err
                             :command '("sh" "-c" "echo o; echo e >&2")))
         (pipe (get-buffer-process err)))
    (princ (format "pipe=%S %S\n" (processp pipe) (process-name pipe)))
    (princ (format "query=%S" (process-query-on-exit-flag pipe)))
    (set-process-query-on-exit-flag pipe nil)
    (princ (format " %S\n" (process-query-on-exit-flag pipe)))
    (set-process-plist pipe '(k 1))
    (princ (format "plist=%S\n" (process-get pipe 'k)))
    (set-process-sentinel
     pipe (lambda (p _e)
            (princ (format "pipe-sentinel %S %S\n" (processp p) (process-status p)))))
    (set-process-sentinel
     proc (lambda (p _e)
            (with-current-buffer (process-buffer p)
              (princ (format "main %S %S\n" (process-exit-status p) (buffer-string))))
            (setq par-err-done err)))))
(run-with-timer 0.05 nil #'par-err-start)
(dotimes (_ 60) (sit-for 0.05))
(with-current-buffer par-err-done (princ (format "stderr=%S\n" (buffer-string))))
