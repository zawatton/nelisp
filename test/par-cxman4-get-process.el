;;; par-cxman4-get-process.el --- Process lookup parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-get-process" nil "/bin/cat")))
  (unwind-protect
      (prin1 (list (eq process (get-process "cxman4-get-process"))
                   (get-process "cxman4-absent-process")
                   (cxman4-capture-call #'get-process 17)))
    (delete-process process)))
(terpri)
