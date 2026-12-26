;;; par-cxman4-condition-wait-errors.el --- Condition wait error parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-cc-thread-1.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun condition-wait (&rest arguments)")
      (backward-char (length "(defun condition-wait (&rest arguments)"))
      (eval (read (current-buffer))))))

(prin1 (list (condition-case err (condition-wait)
               (error (list (car err) (cdr err))))
             (condition-case err (condition-wait nil)
               (error (list (car err) (cdr err))))
             (condition-case err (condition-wait nil nil)
               (error (list (car err) (cdr err))))))
(terpri)
