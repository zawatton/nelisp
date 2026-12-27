;;; par-cxman4-tabulated-list-header-overlay.el --- Tabulated header overlay parity -*- lexical-binding: t; -*-
(require 'tabulated-list)
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-list.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun tabulated-list-header-overlay-p (&rest arguments)")
      (backward-char
       (length "(defun tabulated-list-header-overlay-p (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (dolist (value
           (list
            (null (tabulated-list-header-overlay-p))
            (let ((overlay (make-overlay (point-min) (point-min))))
              (overlay-put overlay 'fake-header t)
              (and (tabulated-list-header-overlay-p) t))
            (cxman4-capture-call #'tabulated-list-header-overlay-p nil nil)))
    (prin1 value) (terpri)))
