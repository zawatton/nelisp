;;; par-cxman4-oclosure-interactive-form.el --- OClosure interactive metadata parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (oclosure-interactive-form #'ignore)
             (oclosure-interactive-form #'forward-char)
             (cxman4-capture-call #'oclosure-interactive-form)))
(terpri)
