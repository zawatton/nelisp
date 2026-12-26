;;; par-cxman4-smie-close-block.el --- SMIE close block parity -*- lexical-binding: t; -*-
(require 'smie)
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(with-temp-buffer
  (emacs-lisp-mode)
  (insert "(foo")
  (goto-char (point-max))
  (let ((point (smie-close-block))
        (text (buffer-string)))
    (with-temp-buffer
      (emacs-lisp-mode)
      (prin1 (list point text (cxman4-capture-call #'smie-close-block)
                   (cxman4-capture-call #'smie-close-block 1)))
      (terpri))))
