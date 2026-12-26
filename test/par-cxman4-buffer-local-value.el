;;; par-cxman4-buffer-local-value.el --- Buffer local value parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((buffer (generate-new-buffer " *cxman4-value*")))
  (unwind-protect
      (progn
        (with-current-buffer buffer
          (setq-local cxman4-local-value 'local))
        (dolist (value
                 (list
                  (buffer-local-value 'cxman4-local-value buffer)
                  (cxman4-capture-call #'buffer-local-value 'cxman4-never-bound buffer)
                  (cxman4-capture-call #'buffer-local-value 'only-one)))
          (prin1 value) (terpri)))
    (kill-buffer buffer)))
