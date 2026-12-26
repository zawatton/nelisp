;;; par-cxman4-buffer-locals.el --- Buffer local parity -*- lexical-binding: t; -*-

(defvar cxman4-local-test-value 17)
(defun cxman4-capture-error (function &rest arguments)
  (condition-case err
      (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (list
  (list (with-temp-buffer
          (list (make-local-variable 'cxman4-local-test-value)
                (make-local-variable 'cxman4-local-test-value)))
        (cxman4-capture-error #'make-local-variable))
  (list (with-temp-buffer
          (list (local-variable-p 'cxman4-local-test-value)
                (local-variable-p 'cxman4-local-test-value (current-buffer))))
        (cxman4-capture-error #'local-variable-p))
  (list (with-temp-buffer
          (make-local-variable 'cxman4-local-test-value)
          (list (kill-local-variable 'cxman4-local-test-value)
                (kill-local-variable 'cxman4-local-test-value)))
        (cxman4-capture-error #'kill-local-variable))
  (list (with-temp-buffer
          (list (buffer-local-value 'cxman4-local-test-value (current-buffer))
                (buffer-local-value 'major-mode (current-buffer))))
        (cxman4-capture-error #'buffer-local-value 'major-mode 17))))
(terpri)
