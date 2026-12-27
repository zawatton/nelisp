;;; par-cxman4-network-lookup-address-info.el --- numeric address lookup parity -*- lexical-binding: t; -*-
(defun cxman4-capture-call (function &rest arguments)
  (condition-case err (apply function arguments)
    (error (list (car err) (cdr err)))))
(prin1 (list (listp (network-lookup-address-info "127.0.0.1" 'ipv4 'numeric))
             (listp (network-lookup-address-info "::1" 'ipv6 'numeric))
             (cxman4-capture-call #'network-lookup-address-info)
             (cxman4-capture-call #'network-lookup-address-info
                                  "127.0.0.1" nil 'numeric nil)))
(terpri)
