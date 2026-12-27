;;; par-cxman4-read-command.el --- batch command completion reads -*- lexical-binding: t; -*-
(defun cxman4-read-command-capture (&rest args)
  (condition-case err (apply #'read-command args)
    (error (list (car err) (cdr err)))))
(prin1 (list (read-command "Command: ")
             (read-command "Empty: ")
             (cxman4-read-command-capture nil)))
(terpri)
