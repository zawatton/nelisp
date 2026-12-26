;;; par-cxman4-buffer-ticks.el --- Buffer tick parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((buffer (generate-new-buffer " *cxman4-ticks*")))
  (unwind-protect
      (progn
        (with-current-buffer buffer (setq-local cxman4-local-mark 'v) (insert "x"))
        (dolist (value
                 (list
                  (buffer-modified-tick buffer)
                  (buffer-modified-tick nil)
                  (cxman4-capture-call #'buffer-modified-tick 'bad)
                  (buffer-chars-modified-tick buffer)
                  (buffer-chars-modified-tick nil)
                  (cxman4-capture-call #'buffer-chars-modified-tick 'bad)
                  (and (assq 'cxman4-local-mark (buffer-local-variables buffer)) t)
                  (and (assq 'cxman4-local-mark (buffer-local-variables buffer)) t)
                  (cxman4-capture-call #'buffer-local-variables 'bad)))
          (prin1 value) (terpri)))
    (kill-buffer buffer)))
