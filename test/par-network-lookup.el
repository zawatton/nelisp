;;; par-network-lookup.el --- network-lookup-address-info parity -*- lexical-binding: t; -*-

;; Numeric hosts and /etc/hosts only: no row may need a name server.

(defun par-network-lookup--row (&rest args)
  (prin1 (cons args
               (condition-case err
                   (list 'ok (apply #'network-lookup-address-info args))
                 (error (list 'error err)))))
  (terpri))

(par-network-lookup--row "127.0.0.1")
(par-network-lookup--row "127.0.0.1" 'ipv4)
(par-network-lookup--row "1.2.3.4" nil 'numeric)
(par-network-lookup--row "255.255.255.255" 'ipv4 'numeric)
(par-network-lookup--row "0.0.0.0")
(par-network-lookup--row "localhost" 'ipv4)
(par-network-lookup--row "::1")
(par-network-lookup--row "::1" 'ipv6 'numeric)
(par-network-lookup--row "fe80::1234:5678:9abc:def0" nil 'numeric)
(par-network-lookup--row "::ffff:10.0.0.1" 'ipv6 'numeric)
(par-network-lookup--row "1.2.3.4" 'ipv6 'numeric)
(par-network-lookup--row "::1" 'ipv4 'numeric)
(par-network-lookup--row "nohost.invalid" nil 'numeric)
(par-network-lookup--row "127.0.0.1" 'ipv5)
(par-network-lookup--row "127.0.0.1" nil 'other)
(par-network-lookup--row 42)
(par-network-lookup--row 'localhost)
(par-network-lookup--row "b\u00fccher.invalid")
