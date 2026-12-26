;;; par-cxman4-major-mode-suspend-restore.el --- Major mode suspend parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (with-temp-buffer
            (text-mode) (major-mode-suspend)
            (and (eq major-mode 'fundamental-mode)
                 (eq major-mode--suspended 'text-mode)))
          (with-temp-buffer
            (fundamental-mode) (major-mode-suspend)
            (null major-mode--suspended))
          (cxman4-capture-call #'major-mode-suspend nil)
          (with-temp-buffer
            (text-mode) (major-mode-suspend) (major-mode-restore)
            (eq major-mode 'text-mode))
          (with-temp-buffer (major-mode-restore) (eq major-mode 'fundamental-mode))
          (cxman4-capture-call #'major-mode-restore nil nil)))
  (prin1 value) (terpri))
