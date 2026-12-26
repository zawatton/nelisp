;;; par-cxman4-process-tty-name.el --- Process TTY name parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let* ((process-connection-type nil)
       (process (start-process "cxman4-tty" nil "/bin/cat")))
  (unwind-protect
      (dolist (value
               (list
                (process-tty-name process)
                (process-tty-name process)
                (cxman4-capture-call #'process-tty-name 'bad)))
        (prin1 value) (terpri))
    (delete-process process)))
