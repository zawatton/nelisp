;;; par-cxman4-process-details.el --- process query parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'emacs-process-events--run-from))
    (let ((source-file (expand-file-name "../packages/emacs-lib-core/src/emacs-process-events.el"
                                         (file-name-directory test-file))))
      (with-temp-buffer
        (insert-file-contents source-file)
        (goto-char (point-min))
        (search-forward "(defun emacs-process-events--contact-around ")
        (backward-char (length "(defun emacs-process-events--contact-around "))
        (eval (read (current-buffer)))))
    (let ((source-file (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-process-2.el"
                                         (file-name-directory test-file))))
      (with-temp-buffer
        (insert-file-contents source-file)
        (goto-char (point-min))
        (search-forward "(defun process-type ")
        (backward-char (length "(defun process-type "))
        (eval (read (current-buffer)))))))
(let ((pipe (start-process "cxman4-details" nil "/bin/sh" "-c" "sleep 2")))
  (unwind-protect
      (prin1 (list
              (process-type pipe)
              (process-type "cxman4-details")
              (cxman4-capture-call #'process-type 17)
              (process-coding-system pipe)
              (progn (set-process-coding-system pipe 'binary 'binary)
                     (process-coding-system pipe))
              (cxman4-capture-call #'process-coding-system 17)
              (process-contact pipe 'name)
              (process-contact pipe 'buffer)
              (cxman4-capture-call #'process-contact 17)))
    (delete-process pipe)))
(terpri)
