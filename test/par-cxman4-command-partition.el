;;; par-cxman4-command-partition.el --- Command argument partition parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun emacs-process-builtins--partition-arity-advice")
      (backward-char (length "(defun emacs-process-builtins--partition-arity-advice"))
      (eval (read (current-buffer))))
    (unless (advice-member-p #'emacs-process-builtins--partition-arity-advice
                             'multiple-command-partition-arguments)
      (advice-add 'multiple-command-partition-arguments :around
                  #'emacs-process-builtins--partition-arity-advice))))

(prin1 (multiple-command-partition-arguments '("cmd") '("a" "b")))
(terpri)
(prin1 (multiple-command-partition-arguments '("cmd") nil))
(terpri)
(prin1 (condition-case err (multiple-command-partition-arguments)
         (error (list (car err) (cdr err)))) )
(terpri)
