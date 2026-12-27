;;; par-cxman4-completion-table-subvert.el --- transformed completion parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name
        "../packages/emacs-lib-core/src/emacs-minibuffer-builtins.el"
        (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun completion-table-subvert (&rest arguments)")
      (backward-char
       (length "(defun completion-table-subvert (&rest arguments)"))
      (eval (read (current-buffer)) t)
      (search-forward "(defun completion-table-subvert--impl (table s1 s2)")
      (backward-char
       (length "(defun completion-table-subvert--impl (table s1 s2)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-subvert-capture (&rest args)
  (condition-case err (apply #'completion-table-subvert args)
    (error (list (car err) (cdr err)))))
(let* ((table (completion-table-subvert '("xyza" "xyzb") "pre" "xy"))
       (empty (completion-table-subvert nil "pre" "xy")))
  (prin1 (list (funcall table "pre" nil t)
               (funcall table "prez" nil nil)
               (funcall table "other" nil nil)
               (funcall table "pre" nil '(boundaries . ""))
               (funcall empty "pre" nil nil)
               (cxman4-subvert-capture nil)))
  (terpri))
