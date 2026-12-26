;;; par-cxman4-minibuffer-inactive-mode.el --- Inactive minibuffer mode parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (with-temp-buffer
               (insert "old contents")
               (minibuffer-inactive-mode)
               (list major-mode mode-name (buffer-string)))
             (with-temp-buffer
               (minibuffer-inactive-mode)
               (list major-mode mode-name (point-min) (point-max)))
             (cxman4-capture-call #'minibuffer-inactive-mode 'extra)))
(terpri)
