;;; par-cxman4-process-details.el --- process query parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((pipe (start-process "cxman4-details" nil "/bin/sh" "-c" "sleep 2")))
  (unwind-protect
      (prin1 (list
              (process-type pipe)
              (process-type "cxman4-details")
              (cxman4-capture-call #'process-type 17)
              (process-coding-system pipe)
              (progn (set-process-coding-system pipe 'binary 'binary)
                     (process-coding-system pipe))
              (cxman4-capture-call #'process-coding-system 17)
              (process-contact pipe 'name)
              (process-contact pipe 'buffer)
              (cxman4-capture-call #'process-contact 17)))
    (delete-process pipe)))
(terpri)
