;;; par-cxman4-set-buffer-major-mode.el --- Buffer major mode parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-buffer-1.el"
                         (file-name-directory test-file)))
      (search-forward "(defun set-buffer-major-mode (&rest arguments)")
      (backward-char (length "(defun set-buffer-major-mode (&rest arguments)"))
      (eval (read (current-buffer))))))

(prin1 (let ((initial-major-mode 'text-mode))
         (with-temp-buffer
           (set-buffer-major-mode (current-buffer))
           major-mode)))
(terpri)
(prin1 (let ((initial-major-mode 'fundamental-mode))
         (with-temp-buffer
           (set-buffer-major-mode (current-buffer))
           major-mode)))
(terpri)
(prin1 (condition-case err (set-buffer-major-mode)
         (error (list (car err) (cdr err)))))
(terpri)
