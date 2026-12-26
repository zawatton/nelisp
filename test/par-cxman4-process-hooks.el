;;; par-cxman4-process-hooks.el --- Process filter and sentinel parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((process (start-process "cxman4-hook" nil "/bin/cat")))
   (unwind-protect
       (list (list (functionp (process-filter process))
                   (set-process-filter process #'ignore)
                   (eq (process-filter process) #'ignore)
                   (set-process-filter process nil)
                   (process-filter process)
                   (cxman4-capture-call #'set-process-filter 17 #'ignore))
             (list (process-sentinel process)
                   (set-process-sentinel process #'ignore)
                   (eq (process-sentinel process) #'ignore)
                   (set-process-sentinel process nil)
                   (process-sentinel process)
                   (cxman4-capture-call #'set-process-sentinel 17 nil)))
     (delete-process process))))
(terpri)
