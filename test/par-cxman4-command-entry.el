;;; par-cxman4-command-entry.el --- Command entry parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el"
                         (file-name-directory test-file)))
      (search-forward "(defun emacs-command-loop-clear-this-command-keys (&optional keep-record)")
      (backward-char (length "(defun emacs-command-loop-clear-this-command-keys (&optional keep-record)"))
      (eval (read (current-buffer))))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el"
                         (file-name-directory test-file)))
      (search-forward "(defun clear-this-command-keys (&rest arguments)")
      (backward-char (length "(defun clear-this-command-keys (&rest arguments)"))
      (eval (read (current-buffer))))))

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (funcall-interactively #'+ 2 3)
          (funcall-interactively #'list)
          (cxman4-capture-call #'funcall-interactively 1)
          (this-command-keys)
          (this-command-keys-vector)
          (cxman4-capture-call #'this-command-keys 1)
          (clear-this-command-keys)
          (cxman4-capture-call #'clear-this-command-keys 1)
          (this-command-keys)))
  (prin1 value)
  (terpri))
