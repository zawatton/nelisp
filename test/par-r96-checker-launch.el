;;; -*- lexical-binding: t; -*-
(defvar par-r96-checker-child nil)

(if par-r96-checker-child
    (let ((process-connection-type nil)
          (program (expand-file-name invocation-name invocation-directory))
          (output (generate-new-buffer " *par-r96-checker*"))
          process)
      (unwind-protect
          (progn
            (setq process
                  (start-file-process
                   "par-r96-checker" output program "-Q" "--batch" "--eval"
                   "(progn (require 'elisp-mode) (require 'checkdoc) (princ \"checker-ready\"))"))
            (set-process-sentinel process #'ignore)
            (let ((remaining 150))
              (while (and (process-live-p process) (> remaining 0))
                (accept-process-output process 0.05)
                (setq remaining (1- remaining))))
            (while (accept-process-output process 0.01))
            (prin1 (list (process-status process) (process-exit-status process)
                         (with-current-buffer output
                           (equal (buffer-string) "checker-ready"))))
            (terpri))
        (when (and process (process-live-p process)) (delete-process process))
        (kill-buffer output)))
  (let* ((root (getenv "NELISP_HOME"))
         (ne (fboundp 'nemacs-runtime-dump-reinit))
         (program (if ne (expand-file-name "bin/nemacs" root)
                    (expand-file-name invocation-name invocation-directory)))
         (args (list "-Q" "--batch" "--eval"
                     (format "(progn (defvar par-r96-checker-child nil) (let ((par-r96-checker-child t)) (load %S nil t t)))"
                             load-file-name))))
    (with-temp-buffer
      (let ((status (if ne
                        (apply #'call-process "env" nil t nil
                               (concat "NEMACS_RUNTIME_DUMP="
                                       (expand-file-name "build/nemacs-runtime.dump" root))
                               program args)
                      (apply #'call-process program nil t nil args))))
        (if (eq status 0) (princ (buffer-string))
          (prin1 (list 'launcher-exit status))
          (terpri))))))
