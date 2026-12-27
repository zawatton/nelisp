;;; par-cxman4-processp.el --- Process predicate parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../lisp/nelisp-process-buffer.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun processp (&rest arguments)")
      (backward-char (length "(defun processp (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-processp" nil "/bin/cat")))
  (unwind-protect
      (prin1 (list (processp process)
                   (processp nil)
                   (processp 17)
                   (cxman4-capture-call #'processp nil nil)))
    (delete-process process)))
(terpri)
