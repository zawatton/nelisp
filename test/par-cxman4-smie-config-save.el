;;; par-cxman4-smie-config-save.el --- SMIE config save parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((message-function (symbol-function 'message))
      (customize-function (symbol-function 'customize-mark-as-set))
      (messages nil)
      (smie-config nil))
  (unwind-protect
      (progn
        (fset 'message (lambda (&rest args) (setq messages args)))
        (fset 'customize-mark-as-set #'ignore)
        (with-temp-buffer
          (setq major-mode 'fundamental-mode)
          (setq smie-config--buffer-local '((:before . 2)))
          (smie-config-save)
          (let ((saved (list smie-config
                             (null (local-variable-p 'smie-config--buffer-local))))
                (empty (with-temp-buffer
                         (setq major-mode 'fundamental-mode)
                         (smie-config-save)
                         messages)))
            (prin1 (list saved empty
                         (cxman4-capture-call #'smie-config-save t)))
            (terpri))))
    (fset 'message message-function)
    (fset 'customize-mark-as-set customize-function)))
