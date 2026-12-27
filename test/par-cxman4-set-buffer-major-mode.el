;;; par-cxman4-set-buffer-major-mode.el --- Buffer major mode parity -*- lexical-binding: t; -*-

(prin1 (let ((initial-major-mode 'text-mode))
         (with-temp-buffer
           (set-buffer-major-mode (current-buffer))
           major-mode)))
(terpri)
(prin1 (let ((initial-major-mode 'fundamental-mode))
         (with-temp-buffer
           (set-buffer-major-mode (current-buffer))
           major-mode)))
(terpri)
(prin1 (condition-case err (set-buffer-major-mode)
         (error (list (car err) (cdr err)))))
(terpri)
