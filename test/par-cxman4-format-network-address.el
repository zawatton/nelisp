;;; par-cxman4-format-network-address.el --- Network address format parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(dolist (value
         (list
          (format-network-address [127 0 0 1 8080])
          (format-network-address [300 0 0 1])
          (cxman4-capture-call #'format-network-address 42)))
  (prin1 value) (terpri))
