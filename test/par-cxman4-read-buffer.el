;;; par-cxman4-read-buffer-command.el --- batch completion reads -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (load (expand-file-name "cxman4-minibuffer-input-loader.el"
                          (file-name-directory test-file)) nil t))
(defun cxman4-read-buffer-capture (&rest args)
  (condition-case err (apply #'read-buffer args)
    (error (list (car err) (cdr err)))))
(prin1 (list (read-buffer "Buffer: ")
             (read-buffer "Default buffer: " "*scratch*")
             (cxman4-read-buffer-capture nil)))
(terpri)
