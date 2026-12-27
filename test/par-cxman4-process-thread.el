;;; par-cxman4-process-thread.el --- process thread accessors parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-process-thread" nil "cat")))
  (unwind-protect
      (progn
        (prin1 (list (threadp (process-thread process))
                     (set-process-thread process nil)
                     (or (null (process-thread process))
                         (threadp (process-thread process)))))
        (terpri)
        (prin1 (list (cxman4-capture-call #'process-thread 17)
                     (cxman4-capture-call #'set-process-thread process 17)
                     (cxman4-capture-call #'process-thread)
                     (cxman4-capture-call #'set-process-thread process nil nil)))
        (terpri))
    (delete-process process)))
