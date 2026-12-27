;;; par-cxman4-format-prompt.el --- Prompt formatting parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (format-prompt "Name" "default")
             (format-prompt "" nil)
             (cxman4-capture-call #'format-prompt 17 nil)))
(terpri)
