;;; par-cxman4-clear-command-keys.el --- Clear command key accumulator -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop.el" (file-name-directory test-file)))
      (search-forward "(defun emacs-command-loop-clear-this-command-keys (&optional keep-record)")
      (backward-char (length "(defun emacs-command-loop-clear-this-command-keys (&optional keep-record)"))
      (eval (read (current-buffer))))))

(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents (expand-file-name "../packages/emacs-lib-core/src/emacs-command-loop-builtins.el" (file-name-directory test-file)))
      (search-forward "(defun clear-this-command-keys (&rest arguments)")
      (backward-char (length "(defun clear-this-command-keys (&rest arguments)"))
      (eval (read (current-buffer))))))

(prin1 (list (clear-this-command-keys)
             (this-command-keys)
             (this-command-keys-vector)))
(terpri)
(prin1 (list (clear-this-command-keys t)
             (this-command-keys)
             (this-command-keys-vector)))
(terpri)
(prin1 (condition-case err (clear-this-command-keys nil t)
          (error (list (car err) (cdr err)))))
(terpri)
