;;; par-cxman4-major-mode-remap.el --- Major mode remap parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((major-mode-remap-alist nil))
  (dolist (value
           (list
            (major-mode-remap 'text-mode)
            (major-mode-remap nil)
            (cxman4-capture-call #'major-mode-remap)))
    (prin1 value) (terpri)))
