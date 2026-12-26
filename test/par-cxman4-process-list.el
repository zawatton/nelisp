;;; par-cxman4-process-list.el --- Process listing parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-list" nil "/bin/cat")))
  (unwind-protect
      (dolist (value
               (list
                (and (memq process (process-list)) t)
                (and (process-list) t)
                (cxman4-capture-call #'process-list 'extra)))
        (prin1 value) (terpri))
    (delete-process process)))
