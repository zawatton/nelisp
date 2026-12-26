;;; par-cxman4-process-hooks.el --- Process filter and sentinel parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp-process-buffer-p))
    (dolist (entry '(("../lisp/nelisp-process-buffer.el"
                      nelisp-process-buffer-get nelisp-process-buffer-put)
                     ("../packages/nelisp-process-adapter/src/nelisp-process-adapter.el"
                      process-filter process-sentinel
                      set-process-filter set-process-sentinel)))
      (with-temp-buffer
        (insert-file-contents (expand-file-name (car entry)
                                                (file-name-directory test-file)))
        (dolist (name (cdr entry))
          (goto-char (point-min))
          (search-forward (format "(defun %s " name))
          (backward-char (length (format "(defun %s " name)))
          (eval (read (current-buffer))))))))
(prin1
 (let ((process (start-process "cxman4-hook" nil "/bin/cat")))
   (unwind-protect
       (list (list (functionp (process-filter process))
                   (set-process-filter process #'ignore)
                   (eq (process-filter process) #'ignore)
                   (set-process-filter process nil)
                   (process-filter process)
                   (cxman4-capture-call #'set-process-filter 17 #'ignore))
             (list (process-sentinel process)
                   (set-process-sentinel process #'ignore)
                   (eq (process-sentinel process) #'ignore)
                   (set-process-sentinel process nil)
                   (process-sentinel process)
                   (cxman4-capture-call #'set-process-sentinel 17 nil)))
     (delete-process process))))
(terpri)
