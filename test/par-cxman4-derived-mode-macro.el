;;; par-cxman4-derived-mode-macro.el --- Derived mode macro parity -*- lexical-binding: t; -*-

(prin1 (progn
         (eval '(define-derived-mode cxman4-mode fundamental-mode "CX4"))
         (with-temp-buffer
           (cxman4-mode)
           (list major-mode mode-name (derived-mode-p 'fundamental-mode)))))
(terpri)
(prin1 (progn
         (eval '(define-derived-mode cxman4-empty-mode fundamental-mode ""))
         (with-temp-buffer
           (cxman4-empty-mode)
           (list major-mode mode-name (derived-mode-p 'fundamental-mode)))))
(terpri)
(prin1 (condition-case err (macroexpand '(define-derived-mode))
         (error (list (car err) (cdr err)))))
(terpri)
