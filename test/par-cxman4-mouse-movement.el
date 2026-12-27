;;; par-cxman4-mouse-movement.el --- mouse movement predicate parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-mouse.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun mouse-movement-p (&rest arguments)")
      (backward-char (length "(defun mouse-movement-p (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (mouse-movement-p '(mouse-movement (0 0)))
             (mouse-movement-p '(mouse-1 (0 0)))
             (mouse-movement-p nil)
             (mouse-movement-p 17)
             (cxman4-capture-call #'mouse-movement-p)
             (cxman4-capture-call #'mouse-movement-p nil nil)))
(terpri)
