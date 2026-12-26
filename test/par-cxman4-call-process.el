;;; par-cxman4-call-process.el --- Call process parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun emacs-process-builtins-check-call-arguments ")
      (backward-char (length "(defun emacs-process-builtins-check-call-arguments "))
      (eval (read (current-buffer)))
      (search-forward "(defun call-process (&rest arguments)")
      (backward-char (length "(defun call-process (&rest arguments)"))
      (eval (read (current-buffer))))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun emacs-process-process-file (&rest arguments)")
      (backward-char (length "(defun emacs-process-process-file (&rest arguments)"))
      (eval (read (current-buffer))))
    (defalias 'process-file #'emacs-process-process-file)))

(prin1 (list (call-process "/bin/true" nil nil nil)
             (call-process "/bin/true")
             (condition-case err (call-process)
               (error (list (car err) (cdr err))))))
(terpri)
(prin1 (list (process-file "/bin/true" nil nil nil)
             (process-file "/bin/true")
             (condition-case err (process-file)
               (error (list (car err) (cdr err))))))
(terpri)
