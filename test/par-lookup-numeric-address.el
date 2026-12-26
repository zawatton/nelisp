;;; -*- lexical-binding: t -*-
(dolist (a '("127.0.0.1" "1.1.1.1" "255.255.255.255" "256.0.0.1" "1.2.3" "127.1" "0x7f.1" "010.0.0.1" "1" "::1" "::" "fe80::1" "1::2:3" "::ffff:1.2.3.4" "2001:db8:0:0:0:0:2:1" "1:2:3:4:5:6:7" "1::2::3" " 1.2.3.4" "1.2.3.4 " "localhost." ""))
  (dolist (f '(nil ipv4 ipv6))
    (princ (format "%S %S %S\n" a f (network-lookup-address-info a f 'numeric)))))
