;;; par-cxman4-process-buffer.el --- Process buffer parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp-process-buffer-p))
    (unless (boundp 'nelisp-process-buffer--original-buffer)
      (defvar nelisp-process-buffer--original-buffer (symbol-function 'process-buffer)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../lisp/nelisp-process-buffer.el"
                                              (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun process-buffer ")
      (backward-char (length "(defun process-buffer "))
      (eval (read (current-buffer))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((buffer (generate-new-buffer " *cxman4-process-buffer*")) process no-buffer-process)
  (unwind-protect
      (progn
        (setq process (start-process "cxman4-process-buffer" buffer "/bin/cat")
              no-buffer-process (start-process "cxman4-no-process-buffer" nil "/bin/cat"))
        (prin1 (list (eq (process-buffer process) buffer)
                     (process-buffer no-buffer-process)
                     (cxman4-capture-call #'process-buffer 17))))
    (when (process-live-p process) (delete-process process))
    (when (process-live-p no-buffer-process) (delete-process no-buffer-process))
    (kill-buffer buffer)))
(terpri)
