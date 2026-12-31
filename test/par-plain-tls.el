;;; par-plain-tls.el --- TLS providers from a plain start -*- lexical-binding: t; -*-
;; GNU Emacs supplies the primitives; NeLisp's plain start loads their owner.
(unless (fboundp 'gnutls-boot)
  (require 'emacs-cc-gnutls-1))
(require 'network-stream)
(prin1 (list (fboundp 'gnutls-available-p)
             (fboundp 'gnutls-boot)
             (featurep 'network-stream)
             (not (null (gnutls-available-p)))))
(terpri)
(prin1 (condition-case err
           (gnutls-boot nil 'gnutls-x509pki nil)
         (error (car err))))
(terpri)
