;;; par-cxman4-process-region.el --- Process region parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-process-builtins.el"
                         (file-name-directory test-file)))
      (dolist (definition
               '("(defun emacs-process-builtins--check-string"
                 "(defun emacs-process-builtins-check-call-arguments"
                 "(defun emacs-process-builtins--region-position"
                 "(defun call-process-region (&rest arguments)"))
        (goto-char (point-min))
        (search-forward definition)
        (backward-char (length definition))
        (eval (read (current-buffer)))))))

(prin1 (with-temp-buffer
         (insert "cxman4")
         (let ((status (call-process-region (point-min) (point-max)
                                            "/bin/cat" nil nil nil)))
           (list status (buffer-string)))))
(terpri)
(prin1 (with-temp-buffer
         (list (call-process-region (point-min) (point-max)
                                    "/bin/cat" nil nil nil)
               (buffer-string))))
(terpri)
(prin1 (condition-case err (call-process-region)
         (error (list (car err) (cdr err)))) )
(terpri)
