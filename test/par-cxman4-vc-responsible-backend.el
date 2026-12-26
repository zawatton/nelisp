;;; par-cxman4-vc-responsible-backend.el --- VC responsibility parity -*- lexical-binding: t; -*-
(require 'vc)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((vc-handled-backends nil)
      (directory (make-temp-file "cxman4-vc-" t)))
  (unwind-protect
      (prin1 (list (vc-responsible-backend directory t)
                   (vc-responsible-backend (expand-file-name "missing" directory) t)
                   (cxman4-capture-call #'vc-responsible-backend)
                   (cxman4-capture-call #'vc-responsible-backend directory t nil)))
    (delete-directory directory t)))
(terpri)
