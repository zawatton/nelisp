;;; par-cxman4-smie-config-show-indent.el --- SMIE indent display parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((trace (symbol-function 'smie-config--get-trace))
      (msg (symbol-function 'message))
      (seen nil))
  (unwind-protect
      (progn
        (fset 'smie-config--get-trace (lambda () nil))
        (fset 'message (lambda (&rest arguments) (setq seen arguments)))
        (smie-config-show-indent)
        (let ((normal seen))
          (setq seen nil)
          (smie-config-show-indent t)
          (prin1 (list normal seen
                       (cxman4-capture-call #'smie-config-show-indent nil nil)))
          (terpri)))
    (fset 'smie-config--get-trace trace)
    (fset 'message msg)))
