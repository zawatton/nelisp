;;; par-cxman4-documentation.el --- Documentation lookup parity -*- lexical-binding: t; -*-

(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (stringp (documentation 'car t))
             (cxman4-capture-call #'documentation 'cxman4-no-documentation t)
             (cxman4-capture-call #'documentation 17 t)))
(terpri)
