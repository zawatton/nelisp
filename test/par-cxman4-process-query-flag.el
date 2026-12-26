;;; par-cxman4-process-query-flag.el --- Process exit query flag parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (let ((process (start-process "cxman4-query" nil "/bin/cat")))
   (unwind-protect
       (list (list (process-query-on-exit-flag process)
                   (progn (set-process-query-on-exit-flag process nil)
                          (process-query-on-exit-flag process))
                   (cxman4-capture-call #'process-query-on-exit-flag 17))
             (list (set-process-query-on-exit-flag process t)
                   (set-process-query-on-exit-flag process nil)
                   (cxman4-capture-call #'set-process-query-on-exit-flag 17 t)))
     (delete-process process))))
(terpri)
