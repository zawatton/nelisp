;;; par-cxman4-call-shell-region.el --- Shell region parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun emacs-process-builtins--call-shell-region-arity-advice")
      (backward-char
       (length "(defun emacs-process-builtins--call-shell-region-arity-advice"))
      (eval (read (current-buffer))))
    (unless (advice-member-p #'emacs-process-builtins--call-shell-region-arity-advice
                             'call-shell-region)
      (advice-add 'call-shell-region :around
                  #'emacs-process-builtins--call-shell-region-arity-advice))))

(prin1 (with-temp-buffer
         (insert "cxman4")
         (let ((status (call-shell-region (point-min) (point-max)
                                          "cat" nil nil)))
           (list status (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer
         (list (call-shell-region (point-min) (point-max) "cat" nil nil)
               (buffer-string))))
(terpri)
(prin1 (condition-case err (call-shell-region)
         (error (list (car err) (cdr err)))))
(terpri)
