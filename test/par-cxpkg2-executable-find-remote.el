;; -*- lexical-binding: t; -*-
(require 'tramp)
(add-to-list
 'tramp-methods
 '("mock"
   (tramp-login-program "sh")
   (tramp-login-args (("-i")))
   (tramp-direct-async ("-c"))
   (tramp-remote-shell "/bin/sh")
   (tramp-remote-shell-args ("-c"))
   (tramp-connection-timeout 10)))
(add-to-list 'tramp-default-host-alist
             `( "\\`mock\\'" nil ,(system-name)))
(let ((default-directory "/mock::/"))
  (prin1 (and (member (executable-find "sh" t) '("/usr/bin/sh" "/bin/sh")) t)))
(terpri)
