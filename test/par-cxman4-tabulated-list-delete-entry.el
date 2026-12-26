;;; par-cxman4-tabulated-list-delete-entry.el --- Tabulated delete parity -*- lexical-binding: t; -*-
(require 'tabulated-list)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (with-temp-buffer
            (insert "row\n")
            (put-text-property (point-min) (1- (point-max)) 'tabulated-list-id 'cx4-id)
            (put-text-property (point-min) (1- (point-max)) 'tabulated-list-entry ["row"])
            (equal (tabulated-list-delete-entry) '(cx4-id ["row"])))
          (with-temp-buffer (null (tabulated-list-delete-entry)))
          (cxman4-capture-call #'tabulated-list-delete-entry nil)))
  (prin1 value) (terpri))
