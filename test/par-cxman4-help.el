;;; par-cxman4-help.el --- Key description parity -*- lexical-binding: t; -*-

(prin1 (list (key-description (kbd "C-x C-f"))
             (key-description (kbd "C-x") (kbd "C-c"))))
(terpri)
(prin1 (list (key-description [])
             (key-description (kbd "λ"))))
(terpri)
(prin1 (list (condition-case err (key-description)
               (error (list (car err) (cdr err))))
             (condition-case err (key-description [] nil nil)
               (error (list (car err) (cdr err))))) )
(terpri)
