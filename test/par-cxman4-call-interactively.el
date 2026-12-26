;;; par-cxman4-call-interactively.el --- Interactive call parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(defun cxman4-interactive-normal () (interactive) 'normal)
(defun cxman4-interactive-prefix (arg) (interactive "P") arg)
(prin1 (list (call-interactively #'cxman4-interactive-normal)
             (let ((current-prefix-arg '(4)))
               (call-interactively #'cxman4-interactive-prefix))
             (cxman4-capture-call #'call-interactively 17)))
(terpri)
