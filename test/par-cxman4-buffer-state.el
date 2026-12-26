;;; par-cxman4-buffer-state.el --- Buffer state parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((buffer (generate-new-buffer " *cxman4-state*")))
  (unwind-protect
      (progn
        (with-current-buffer buffer (insert "abc") (set-buffer-modified-p nil))
        (dolist (value
                 (list
                  (buffer-modified-p buffer)
                  (buffer-modified-p nil)
                  (cxman4-capture-call #'buffer-modified-p 'bad))
                 ) (prin1 value) (terpri))
        (dolist (value
                 (list
                  (with-current-buffer buffer (set-buffer-modified-p t))
                  (with-current-buffer buffer (set-buffer-modified-p nil))
                  (cxman4-capture-call #'set-buffer-modified-p t 'bad)))
          (prin1 value) (terpri))
        (with-current-buffer buffer (insert "abc"))
        (dolist (value
                 (list
                  (buffer-size buffer)
                  (buffer-size nil)
                  (cxman4-capture-call #'buffer-size 'bad)))
          (prin1 value) (terpri)))
    (kill-buffer buffer)))
