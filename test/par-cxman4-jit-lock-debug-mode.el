;;; par-cxman4-jit-lock-debug-mode.el --- jit lock debug mode parity -*- lexical-binding: t; -*-
(require 'jit-lock)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((old jit-lock-debug-mode))
  (unwind-protect
      (progn
        (jit-lock-debug-mode 1)
        (let ((enabled jit-lock-debug-mode))
          (jit-lock-debug-mode -1)
          (prin1 (list enabled jit-lock-debug-mode
                       (cxman4-capture-call #'jit-lock-debug-mode 1 2)))
          (terpri)))
    (jit-lock-debug-mode (if old 1 -1))))
