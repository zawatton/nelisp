;;; par-cxman4-called-interactively-p.el --- Interactive state parity -*- lexical-binding: t; -*-

(defun cxman4-interactive-any () (interactive) (called-interactively-p 'any))
(defun cxman4-interactive-user () (interactive) (called-interactively-p 'interactive))
(prin1 (list (cxman4-interactive-any)
             (call-interactively #'cxman4-interactive-any)
             (call-interactively #'cxman4-interactive-user)
             (called-interactively-p 'unknown)))
(terpri)
