;;; par-cxman4-format-mode-line.el --- Mode line formatting parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (format-mode-line "text")
             (format-mode-line "")
             (cxman4-capture-call #'format-mode-line 17)))
(terpri)
