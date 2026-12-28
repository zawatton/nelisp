;;; par-cxman4-process-send.el --- Process send parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((buffer (generate-new-buffer " *cxman4-send*"))
       process)
   (unwind-protect
       (progn
         (setq process (start-process "cxman4-cat" buffer "/bin/cat"))
         (let ((result (list (process-send-string process "alpha")
                             (process-send-string process "")
                             (cxman4-capture-call #'process-send-string process 17))))
           (process-send-eof process)
           (let ((eof-result (list (process-send-eof process)
                                   (cxman4-capture-call #'process-send-eof 17))))
             (while (process-live-p process) (accept-process-output process 0.05))
             (list result eof-result (with-current-buffer buffer (buffer-string)))))
     (when (and process (process-live-p process)) (delete-process process))
     (kill-buffer buffer)))))
(terpri)
