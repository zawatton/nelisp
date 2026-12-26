;;; par-cxman4-help-setup-xref.el --- help xref setup parity -*- lexical-binding: t; -*-
(require 'help-mode)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(let ((help-xref-stack nil)
      (help-xref-forward-stack '(older))
      (help-xref-stack-item nil))
  (unwind-protect
      (progn
        (help-setup-xref (cons #'identity '(value)) nil)
        (let ((state (list (length help-xref-stack) help-xref-forward-stack)))
          (setq help-xref-stack-item (cons #'car '(value)))
          (help-setup-xref (cons #'car '(value)) t)
          (prin1 (list state (length help-xref-stack) help-xref-forward-stack
                       (cxman4-capture-call #'help-setup-xref)
                       (cxman4-capture-call #'help-setup-xref '(value) nil t)))
          (terpri)))
    (when (get-buffer "*Help*") (kill-buffer "*Help*"))))
