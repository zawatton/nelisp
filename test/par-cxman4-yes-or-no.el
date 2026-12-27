;;; par-cxman4-yes-or-no.el --- batch yes/no prompts -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (load (expand-file-name "cxman4-minibuffer-input-loader.el"
                          (file-name-directory test-file)) nil t))
(defun cxman4-yes-no-capture (&rest args)
  (condition-case err (apply #'yes-or-no-p args)
    (error (list (car err) (cdr err)))))
(prin1 (list (yes-or-no-p "Continue?")
             (yes-or-no-p "Stop? ")
             (cxman4-yes-no-capture nil)))
(terpri)
