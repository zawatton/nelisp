;;; par-cxman4-mode-predicates.el --- Mode predicate parity -*- lexical-binding: t; -*-

(prin1 (progn
         (text-mode)
         (list (derived-mode-p 'text-mode)
               (derived-mode-p)
               (derived-mode-p 17)
               (provided-mode-derived-p 'text-mode 'text-mode)
               (provided-mode-derived-p 'text-mode nil)
               (condition-case err (provided-mode-derived-p 'text-mode)
                 (error (list (car err) (cdr err)))))))
(terpri)
