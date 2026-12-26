;;; par-cxman4-process-shell-command.el --- Shell process parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun emacs-process-builtins--process-file-shell-command-arity-advice")
      (backward-char
       (length "(defun emacs-process-builtins--process-file-shell-command-arity-advice"))
      (eval (read (current-buffer))))
    (unless (advice-member-p
             #'emacs-process-builtins--process-file-shell-command-arity-advice
             'process-file-shell-command)
      (advice-add 'process-file-shell-command :around
                  #'emacs-process-builtins--process-file-shell-command-arity-advice))))

(prin1 (list (call-process-shell-command "printf cxman4" nil nil nil)
             (process-file-shell-command "printf cxman4" nil nil nil)))
(terpri)
(prin1 (list (call-process-shell-command "" nil nil nil)
             (process-file-shell-command "" nil nil nil)))
(terpri)
(prin1 (list (condition-case err (call-process-shell-command)
               (error (list (car err) (cdr err))))
             (condition-case err (process-file-shell-command)
               (error (list (car err) (cdr err))))))
(terpri)
