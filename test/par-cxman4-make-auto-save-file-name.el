;;; par-cxman4-make-auto-save-file-name.el --- Auto save name parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (with-temp-buffer
            (setq buffer-file-name "/tmp/cxman4-file")
            (stringp (make-auto-save-file-name)))
          (with-temp-buffer (stringp (make-auto-save-file-name)))
          (cxman4-capture-call #'make-auto-save-file-name 1)))
  (prin1 value) (terpri))
