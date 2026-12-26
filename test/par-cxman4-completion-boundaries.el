;;; par-cxman4-completion-boundaries.el --- Completion boundary parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((table '("alpha" "alpine" "beta")))
  (prin1 (list (completion-boundaries "al" table nil "")
               (completion-boundaries "z" table nil "")
               (cxman4-capture-call #'completion-boundaries 17 table nil "")))
  (terpri))
