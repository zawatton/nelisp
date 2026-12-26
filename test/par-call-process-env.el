;;; -*- lexical-binding: t -*-
;; The child sees `process-environment' whatever the destination.
(let ((process-environment (append '("PARV=one" "PARV=two" "HOME") process-environment))
      (cmd "echo \"[$PARV] [${HOME-unset}]\"")
      (errfile (make-temp-file "parenv")))
  (dolist (destination (list t '(t t) '(t nil) (list t errfile)))
    (with-temp-buffer
      (call-process "/bin/sh" nil destination nil "-c" cmd)
      (prin1 (buffer-string)) (terpri)))
  (with-temp-buffer
    (call-process-region "x" nil "/bin/sh" nil t nil "-c" cmd)
    (prin1 (buffer-string)) (terpri))
  (delete-file errfile))
