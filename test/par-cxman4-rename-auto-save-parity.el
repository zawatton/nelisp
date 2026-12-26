;;; par-cxman4-rename-auto-save-parity.el --- Auto-save naming -*- lexical-binding: t; -*-
(require 'files)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-files-gnu.el"
                         (file-name-directory test-file)))
      (search-forward "(defun rename-auto-save-file (&rest arguments)")
      (backward-char (length "(defun rename-auto-save-file (&rest arguments)"))
      (eval (read (current-buffer))))))

(prin1 (with-temp-buffer
         (setq buffer-file-name "/tmp/cxman4-renamed")
         (rename-auto-save-file)
         (and (stringp buffer-auto-save-file-name) t)))
(terpri)
(prin1 (with-temp-buffer
         (setq buffer-file-name nil)
         (rename-auto-save-file)
         (and (stringp buffer-auto-save-file-name) t)))
(terpri)
(prin1 (condition-case err (rename-auto-save-file 17)
         (error (list (car err) (cdr err)))))
(terpri)
