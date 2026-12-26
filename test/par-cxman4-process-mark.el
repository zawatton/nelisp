;;; par-cxman4-process-mark.el --- Process marker parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((buffer (generate-new-buffer " *cxman4-mark*")) process)
  (unwind-protect
      (progn
        (setq process (start-process "cxman4-mark" buffer "/bin/cat"))
        (let ((initial (process-mark process)))
          (delete-process process)
          (prin1 (list (markerp initial)
                       (markerp (process-mark process))
                       (cxman4-capture-call #'process-mark 17)))))
    (when (process-live-p process) (delete-process process))
    (kill-buffer buffer)))
(terpri)
