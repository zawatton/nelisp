;;; par-cxman4-run-mode-hooks.el --- Mode hook runner parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((cxman4-test-hook-count 0)
      (cxman4-test-hook (lambda () (setq cxman4-test-hook-count (1+ cxman4-test-hook-count)))))
  (dolist (value
           (list
            (progn (run-mode-hooks 'cxman4-test-hook) cxman4-test-hook-count)
            (run-mode-hooks)
            (cxman4-capture-call #'run-mode-hooks 42)))
    (prin1 value) (terpri)))
