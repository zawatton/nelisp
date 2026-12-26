;;; par-cxman4-current-input-mode.el --- input mode query parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((mode (current-input-mode)))
  (prin1 (list (listp mode) (= (length mode) 4)
               (equal mode (current-input-mode))
               (cxman4-capture-call #'current-input-mode t)))
  (terpri))
