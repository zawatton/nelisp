;;; par-cxman4-jit-lock-unregister.el --- JIT lock removal parity -*- lexical-binding: t; -*-
(require 'jit-lock)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (with-temp-buffer
         (let ((function #'ignore))
           (setq-local jit-lock-functions (list function))
           (jit-lock-unregister function)
           (list jit-lock-functions (and (boundp 'jit-lock-mode) jit-lock-mode)))))
(terpri)
(prin1 (with-temp-buffer
         (setq-local jit-lock-functions nil)
         (jit-lock-unregister #'ignore)
         (list jit-lock-functions (and (boundp 'jit-lock-mode) jit-lock-mode))))
(terpri)
(prin1 (cxman4-capture-call #'jit-lock-unregister))
(terpri)
