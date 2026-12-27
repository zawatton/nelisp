;;; par-cxman4-read-buffer-command.el --- batch completion reads -*- lexical-binding: t; -*-
(defun cxman4-read-buffer-capture (&rest args)
  (condition-case err (apply #'read-buffer args)
    (error (list (car err) (cdr err)))))
(prin1 (list (read-buffer "Buffer: ")
             (read-buffer "Default buffer: " "*scratch*")
             (cxman4-read-buffer-capture nil)))
(terpri)
