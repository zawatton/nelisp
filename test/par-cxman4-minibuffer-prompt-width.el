;;; par-cxman4-minibuffer-prompt-width.el --- minibuffer prompt width parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name
        "../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
        (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun minibuffer-prompt-width (&rest arguments)")
      (backward-char
       (length "(defun minibuffer-prompt-width (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-prompt-width-capture (&rest args)
  (condition-case err (apply #'minibuffer-prompt-width args)
    (error (list (car err) (cdr err)))))
(prin1 (list (minibuffer-prompt-width)
             (with-temp-buffer (minibuffer-prompt-width))
             (cxman4-prompt-width-capture nil)))
(terpri)
