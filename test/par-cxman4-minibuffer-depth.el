;;; par-cxman4-minibuffer-depth.el --- Minibuffer depth parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-server-client-polyfills.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun minibuffer-depth ")
      (backward-char (length "(defun minibuffer-depth "))
      (eval (read (current-buffer))))))
(prin1 (minibuffer-depth))
(terpri)
(with-temp-buffer
  (prin1 (minibuffer-depth))
  (terpri))
(prin1 (condition-case err (minibuffer-depth 'extra)
         (error (list (car err) (cdr err)))))
(terpri)
