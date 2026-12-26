;;; par-cxman4-force-mode-line-update.el --- Mode line update parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (force-mode-line-update)
          (force-mode-line-update t)
          (cxman4-capture-call #'force-mode-line-update nil nil)))
  (prin1 value) (terpri))
