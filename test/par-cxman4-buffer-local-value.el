;;; par-cxman4-buffer-local-value.el --- Buffer local value parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../lisp/nelisp-stdlib-misc.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defvar nelisp-stdlib-misc--original-buffer-local-value")
      (backward-char
       (length "(defvar nelisp-stdlib-misc--original-buffer-local-value"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun buffer-local-value (&rest arguments)")
      (backward-char (length "(defun buffer-local-value (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(let ((buffer (generate-new-buffer " *cxman4-value*")))
  (unwind-protect
      (progn
        (with-current-buffer buffer
          (setq-local cxman4-local-value 'local))
        (dolist (value
                 (list
                  (buffer-local-value 'cxman4-local-value buffer)
                  (cxman4-capture-call #'buffer-local-value 'cxman4-never-bound buffer)
                  (cxman4-capture-call #'buffer-local-value 'only-one)))
          (prin1 value) (terpri)))
    (kill-buffer buffer)))
