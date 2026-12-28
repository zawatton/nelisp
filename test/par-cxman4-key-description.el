;;; par-cxman4-key-description.el --- Key description parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (list (key-description (kbd "C-x"))
        (key-description (vector))
        (cxman4-capture-call #'key-description 17))
  (list (single-key-description ?a)
        (single-key-description '(control ?a))
        (cxman4-capture-call #'single-key-description ?a nil t))))
(terpri)
