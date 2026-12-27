;;; par-cxman4-read-variable.el --- minibuffer variable reads -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (load (expand-file-name "cxman4-minibuffer-input-loader.el"
                          (file-name-directory test-file)) nil t))
(defun cxman4-read-variable-capture (&rest args)
  (condition-case err (apply #'read-variable args)
    (error (list (car err) (cdr err)))))
(prin1 (list (read-variable "Variable: ")
             (read-variable "Default: " 'user-mail-address)
             (cxman4-read-variable-capture nil)))
(terpri)
