;;; par-cxman4-y-or-n.el --- batch single-character prompts -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (load (expand-file-name "cxman4-minibuffer-input-loader.el"
                          (file-name-directory test-file)) nil t))
(defun cxman4-y-or-n-capture (&rest args)
  (condition-case err (apply #'y-or-n-p args)
    (error (list (car err) (cdr err)))))
(prin1 (list (y-or-n-p "Continue?")
             (y-or-n-p "Stop? ")
             (y-or-n-p "Retry?")
             (cxman4-y-or-n-capture nil)))
(terpri)
