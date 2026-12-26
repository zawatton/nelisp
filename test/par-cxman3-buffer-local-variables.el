(defvar cxman3-local-enumeration nil)
(defun cxman3-buffer-local-variables-capture (thunk)
  (condition-case err (funcall thunk)
    (error (list 'error (car err) (cdr err)))))
(with-temp-buffer
  (setq-local cxman3-local-enumeration 'local-value)
  (let ((entry (assq 'cxman3-local-enumeration (buffer-local-variables))))
    (kill-local-variable 'cxman3-local-enumeration)
    (prin1 (list entry
                 (assq 'cxman3-local-enumeration (buffer-local-variables))
                 (cxman3-buffer-local-variables-capture (lambda () (buffer-local-variables 9)))
                 (cxman3-buffer-local-variables-capture (lambda () (buffer-local-variables nil t)))))
    (terpri)))
