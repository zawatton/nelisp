;;; par-org-advice-tier.el --- Advice used by Org at startup -*- lexical-binding: t; -*-

(require 'org)
(with-temp-buffer
  (org-mode)
  (org-mode)
  (prin1 (mapcar (lambda (name) (byte-code-function-p (symbol-function name)))
                 '(advice-add advice--add-function advice--make
                   advice--member-p advice--remove-function
                   advice--interactive-form-1
                   advice--interactive-form)))
  (terpri)
  (dolist (entry org-fold-catch-invisible-edits-commands)
    (let ((count 0))
      (advice-mapc (lambda (fn _props)
                     (when (eq fn 'org-fold-check-before-invisible-edit-maybe)
                       (setq count (1+ count))))
                   (car entry))
      (prin1 (list (car entry) count))
      (terpri))))
