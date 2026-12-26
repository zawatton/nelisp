;;; par-cxman4-set-process-buffer.el --- Process buffer mutation parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp-process-buffer-p))
    (unless (boundp 'nelisp-process-buffer--original-buffer)
      (defvar nelisp-process-buffer--original-buffer (symbol-function 'process-buffer)))
    (unless (boundp 'nelisp-process-buffer--original-put)
      (defvar nelisp-process-buffer--original-put (symbol-function 'process-put)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../lisp/nelisp-process-buffer.el"
                                              (file-name-directory test-file)))
      (dolist (name '(nelisp-process-buffer-get nelisp-process-buffer-put process-buffer set-process-buffer))
        (goto-char (point-min))
        (search-forward (format "(defun %s " name))
        (backward-char (length (format "(defun %s " name)))
        (eval (read (current-buffer)))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((first (generate-new-buffer " *cxman4-buffer-1*"))
      (second (generate-new-buffer " *cxman4-buffer-2*")) process)
  (unwind-protect
      (progn
        (setq process (start-process "cxman4-set-buffer" first "/bin/cat"))
        (prin1 (list (eq (set-process-buffer process second) second)
                     (eq (process-buffer process) second)
                     (set-process-buffer process nil)
                     (process-buffer process)
                     (cxman4-capture-call #'set-process-buffer 17 nil))))
    (when (process-live-p process) (delete-process process))
    (kill-buffer first)
    (kill-buffer second)))
(terpri)
