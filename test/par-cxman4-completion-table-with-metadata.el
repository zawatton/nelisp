;;; par-cxman4-completion-table-with-metadata.el --- metadata completion parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name
        "../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
        (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun completion-table-with-metadata (&rest arguments)")
      (backward-char
       (length "(defun completion-table-with-metadata (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-metadata-capture (&rest args)
  (condition-case err (apply #'completion-table-with-metadata args)
    (error (list (car err) (cdr err)))))
(let* ((metadata '((category . cxman4) (annotation-function . ignore)))
       (table (completion-table-with-metadata '("alpha" "alpine") metadata))
       (empty (completion-table-with-metadata nil nil)))
  (prin1 (list (funcall table "" nil t)
               (funcall table "alp" nil nil)
               (funcall table "" nil 'metadata)
               (funcall empty "" nil t)
               (funcall empty "" nil 'metadata)
               (cxman4-metadata-capture nil)))
  (terpri))
