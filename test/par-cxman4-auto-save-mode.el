;;; par-cxman4-auto-save-mode.el --- Auto save mode parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1
 (with-temp-buffer
   (setq buffer-file-name "/tmp/cxman4-auto-save-mode")
   (let ((enabled (progn (auto-save-mode 1)
                         (and buffer-auto-save-file-name t))))
     (auto-save-mode -1)
     (let ((after-negative (and buffer-auto-save-file-name t)))
       (auto-save-mode 0)
       (list enabled after-negative (and buffer-auto-save-file-name t)
             (cxman4-capture-call #'auto-save-mode "bad"))))))
(terpri)
