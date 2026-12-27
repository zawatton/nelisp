;;; par-cxman4-special-mode.el --- special mode state parity -*- lexical-binding: t; -*-
(defun cxman4-special-capture (&rest args)
  (condition-case err (apply #'special-mode args)
    (error (list (car err) (cdr err)))))
(let ((plain (with-temp-buffer
               (special-mode)
               (list major-mode buffer-read-only (buffer-string))))
      (text (with-temp-buffer
              (insert "sample")
              (special-mode)
              (list major-mode buffer-read-only (buffer-string)))))
  (prin1 (list plain text (cxman4-special-capture 1)))
  (terpri))
