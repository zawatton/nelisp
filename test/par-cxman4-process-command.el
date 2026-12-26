;;; par-cxman4-process-command.el --- Process command parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp-process-buffer-p))
    (unless (boundp 'nelisp-process-buffer--original-command)
      (defvar nelisp-process-buffer--original-command
        (symbol-function 'process-command)))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../lisp/nelisp-process-buffer.el"
                                              (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun process-command ")
      (backward-char (length "(defun process-command "))
      (eval (read (current-buffer))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((process (start-process "cxman4-command" nil "/bin/cat" "marker")))
  (unwind-protect
      (let ((command (process-command process)))
        (prog1 (prin1 (list (and (equal (file-name-nondirectory (car command)) "cat")
                                (equal (cdr command) '("marker")))
                           (progn (delete-process process)
                                  (equal (process-command process) command))
                           (cxman4-capture-call #'process-command 17)))
          (terpri)))
    (when (process-live-p process) (delete-process process))))
