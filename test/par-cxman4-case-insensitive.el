;;; par-cxman4-case-insensitive.el --- File case sensitivity parity -*- lexical-binding: t; -*-

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/files-standalone-buffer.el"
                                              (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun file-name-case-insensitive-p ")
      (backward-char (length "(defun file-name-case-insensitive-p "))
      (eval (read (current-buffer))))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (file-name-case-insensitive-p default-directory)
             (file-name-case-insensitive-p "")
             (cxman4-capture-call #'file-name-case-insensitive-p 17)))
(terpri)
