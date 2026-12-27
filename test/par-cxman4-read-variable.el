;;; par-cxman4-read-variable.el --- minibuffer variable reads -*- lexical-binding: t; -*-
(defun cxman4-read-variable-capture (&rest args)
  (condition-case err (apply #'read-variable args)
    (error (list (car err) (cdr err)))))
(prin1 (list (read-variable "Variable: ")
             (read-variable "Default: " 'user-mail-address)
             (cxman4-read-variable-capture nil)))
(terpri)
