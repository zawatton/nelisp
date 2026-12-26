;;; par-cxman4-set-auto-mode.el --- Auto mode selection parity -*- lexical-binding: t; -*-

(prin1 (with-temp-buffer
         (let ((buffer-file-name "cxman4.foo")
               (auto-mode-alist '(("\\.foo\\'" . text-mode)))
               (inhibit-local-variables t))
           (set-auto-mode)
           major-mode)))
(terpri)
(prin1 (with-temp-buffer
         (let ((buffer-file-name nil))
           (set-auto-mode)
           major-mode)))
(terpri)
(prin1 (condition-case err (set-auto-mode nil nil)
         (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err))))))
(terpri)
