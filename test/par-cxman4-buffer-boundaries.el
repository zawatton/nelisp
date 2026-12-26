;;; par-cxman4-buffer-boundaries.el --- Buffer boundary parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((buffer (generate-new-buffer " *cxman4-bounds*")))
  (unwind-protect
      (progn
        (with-current-buffer buffer (insert "abcdef"))
        (dolist (value
                 (list
                  (with-current-buffer buffer (buffer-narrowed-p))
                  (with-current-buffer buffer
                    (save-restriction (narrow-to-region 2 5) (buffer-narrowed-p)))
                  (cxman4-capture-call #'buffer-narrowed-p 'bad)
                  (with-current-buffer buffer (marker-position (point-min-marker)))
                  (with-current-buffer buffer
                    (save-restriction (narrow-to-region 2 5)
                      (marker-position (point-min-marker))))
                  (cxman4-capture-call #'point-min-marker 1)
                  (with-current-buffer buffer (marker-position (point-max-marker)))
                  (with-current-buffer buffer
                    (save-restriction (narrow-to-region 2 5)
                      (marker-position (point-max-marker))))
                  (cxman4-capture-call #'point-max-marker 1)))
          (prin1 value) (terpri)))
    (kill-buffer buffer)))
