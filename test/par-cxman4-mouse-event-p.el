;;; par-cxman4-mouse-event-p.el --- mouse event predicate parity -*- lexical-binding: t; -*-
(let ((test-file (or load-file-name buffer-file-name)))
  (when (and test-file (fboundp 'nelisp--syscall-path-int))
    (with-temp-buffer
      (insert-file-contents
       (expand-file-name "../packages/emacs-lib-core/src/emacs-mouse.el"
                         (file-name-directory test-file)))
      (goto-char (point-min))
      (search-forward "(defun mouse-event-p (&rest arguments)")
      (backward-char (length "(defun mouse-event-p (&rest arguments)"))
      (eval (read (current-buffer)) t))))
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (mouse-event-p '(mouse-1 (0 0)))
             (mouse-event-p '(mouse-movement (0 0)))
             (mouse-event-p '(key-press ?a))
             (mouse-event-p nil)
             (cxman4-capture-call #'mouse-event-p)
             (cxman4-capture-call #'mouse-event-p nil nil)))
(terpri)
