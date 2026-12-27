;;; par-cxman4-process-running-child.el --- process terminal child parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-process-running" nil "cat")))
  (unwind-protect
      (progn
        (prin1 (list (process-running-child-p process)
                     (cxman4-capture-call #'process-running-child-p nil)
                     (cxman4-capture-call #'process-running-child-p 17)
                     (cxman4-capture-call #'process-running-child-p process nil)))
        (terpri))
    (delete-process process)))
