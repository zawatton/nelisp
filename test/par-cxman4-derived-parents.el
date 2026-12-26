;;; par-cxman4-derived-parents.el --- Derived mode parent parity -*- lexical-binding: t; -*-

(prin1 (progn
         (derived-mode-set-parent 'cxman4-child 'text-mode)
         (derived-mode-all-parents 'cxman4-child)))
(terpri)
(prin1 (progn
         (derived-mode-add-parents 'cxman4-child '(prog-mode special-mode))
         (derived-mode-all-parents 'cxman4-child)))
(terpri)
(prin1 (list (condition-case err (derived-mode-set-parent)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))
             (condition-case err (derived-mode-add-parents 'cxman4-child)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))
             (condition-case err (derived-mode-all-parents 'cxman4-child nil)
               (error (list (car err) (if (eq (car err) 'wrong-number-of-arguments) (cddr err) (cdr err)))))))
(terpri)
