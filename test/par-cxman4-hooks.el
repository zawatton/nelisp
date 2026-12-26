;;; par-cxman4-hooks.el --- Hook list parity -*- lexical-binding: t; -*-

(defvar par-cxman4-hook nil)
(prin1 (let ((par-cxman4-hook nil))
         (add-hook 'par-cxman4-hook 'ignore)
         (list par-cxman4-hook
               (add-hook 'par-cxman4-hook 'ignore t)
               par-cxman4-hook)))
(terpri)
(prin1 (let ((par-cxman4-hook '(ignore forward-char)))
         (remove-hook 'par-cxman4-hook 'ignore)
         (list par-cxman4-hook
               (remove-hook 'par-cxman4-hook 'missing)
               par-cxman4-hook)))
(terpri)
(prin1 (list (condition-case err (add-hook 'par-cxman4-hook)
               (error (list (car err) (cdr err))))
             (condition-case err (remove-hook 'par-cxman4-hook)
               (error (list (car err) (cdr err))))))
(terpri)
