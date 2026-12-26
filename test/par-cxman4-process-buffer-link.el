;;; par-cxman4-process-buffer-link.el --- Process buffer link parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((buffer (generate-new-buffer "*cxman4-process-buffer*"))
       (process (start-process "cxman4-buffer-link" nil "/bin/cat")))
   (unwind-protect
       (progn
         (set-process-buffer process buffer)
         (let ((linked (list (eq (get-buffer-process buffer) process)
                             (eq (process-buffer process) buffer)
                             (cxman4-capture-call #'set-process-buffer process 17)
                             (cxman4-capture-call #'get-buffer-process 17))))
           (set-process-buffer process nil)
           (list linked (process-buffer process) (get-buffer-process buffer)))
     (delete-process process)
     (kill-buffer buffer)))))
(terpri)
