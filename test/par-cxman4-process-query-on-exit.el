;;; par-cxman4-process-query-on-exit.el --- Process exit query parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-query-exit" nil "/bin/cat")))
  (unwind-protect
      (progn
        (dolist (value
                 (list
                  (process-query-on-exit-flag process)
                  (progn (set-process-query-on-exit-flag process nil)
                         (process-query-on-exit-flag process))
                  (cxman4-capture-call #'process-query-on-exit-flag 'bad)))
          (prin1 value) (terpri))
        (dolist (value
                 (list
                  (set-process-query-on-exit-flag process t)
                  (set-process-query-on-exit-flag process nil)
                  (cxman4-capture-call #'set-process-query-on-exit-flag 'bad t)))
          (prin1 value) (terpri)))
    (delete-process process)))
