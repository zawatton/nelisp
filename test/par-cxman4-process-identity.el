;;; par-cxman4-process-identity.el --- Process identity parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((process (start-process "cxman4-id" nil "/bin/sh" "-c" "exit 0"))
       (pipe (make-pipe-process :name "cxman4-pipe" :buffer nil :noquery t)))
   (while (process-live-p process) (accept-process-output process 0.02))
   (unwind-protect
       (list (list (and (integerp (process-id process)) t)
                   (process-id pipe)
                   (cxman4-capture-call #'process-id 17))
             (list (process-name process)
                   (process-name pipe)
                   (cxman4-capture-call #'process-name 17)))
     (delete-process pipe))))
(terpri)
