;;; par-cxman4-minor-mode-macro.el --- Minor mode macro parity -*- lexical-binding: t; -*-

(define-minor-mode cxman4-local-mode "Test local mode." :lighter " C4L")
(define-minor-mode cxman4-global-mode "Test global mode." :global t :lighter " C4G")
(define-minor-mode cxman4-grouped-mode "Test grouped mode." :group 'editing :lighter " C4B")
(prin1
 (with-temp-buffer
   (let ((local-on (progn (cxman4-local-mode 1) cxman4-local-mode))
         (global-on (progn (cxman4-global-mode 1) cxman4-global-mode))
         (group-on (progn (cxman4-grouped-mode 1) cxman4-grouped-mode)))
     (cxman4-local-mode -1)
     (cxman4-global-mode -1)
     (cxman4-grouped-mode -1)
     (list local-on global-on group-on
           cxman4-local-mode cxman4-global-mode cxman4-grouped-mode))))
(terpri)
