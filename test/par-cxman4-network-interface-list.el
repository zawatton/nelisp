;;; par-cxman4-network-interface-list.el --- portable interface list shape -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (listp (network-interface-list))
             (listp (network-interface-list t))
             (listp (network-interface-list nil))
             (cxman4-capture-call #'network-interface-list t nil t)))
(terpri)
