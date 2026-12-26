;;; par-cxman4-processp.el --- Process predicate parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-processp" nil "/bin/cat")))
  (unwind-protect
      (prin1 (list (processp process)
                   (processp nil)
                   (processp 17)
                   (cxman4-capture-call #'processp nil nil)))
    (delete-process process)))
(terpri)
