(status (0 t 9 (:certificates ((:version 3 :serial-number t :issuer "CN=middle" :valid-from "2020-01-01" :valid-to "2099-01-01" :subject "CN=leaf" :public-key-algorithm "EC/ECDSA" :certificate-security-level "High" :signature-algorithm "ECDSA-SHA256" :public-key-id (64 "sha1") :public-key-id-sha256 (102 "sha256") :certificate-id t :pem t) (:version 3 :serial-number t :issuer "CN=root" :valid-from "2020-01-01" :valid-to "2099-01-01" :subject "CN=middle" :public-key-algorithm "EC/ECDSA" :certificate-security-level "High" :signature-algorithm "ECDSA-SHA256" :public-key-id (64 "sha1") :public-key-id-sha256 (102 "sha256") :certificate-id t :pem t)) :certificate t :key-exchange "ECDHE-RSA" :protocol "TLS1.3" :cipher "AES-256-GCM" :mac "AEAD" :encrypt-then-mac nil)))
(status-tls12 (t (:certificates ((:version 3 :serial-number t :issuer "CN=root" :valid-from "2020-01-01" :valid-to "2099-01-01" :subject "CN=good" :public-key-algorithm "EC/ECDSA" :certificate-security-level "High" :signature-algorithm "ECDSA-SHA256" :public-key-id (64 "sha1") :public-key-id-sha256 (102 "sha256") :certificate-id t :pem t)) :certificate t :key-exchange "ECDHE-ECDSA" :protocol "TLS1.2" :cipher "AES-256-GCM" :mac "AEAD" :encrypt-then-mac nil :safe-renegotiation t) t nil t 3 nil nil))
(format (nil t t))
(("good" checked) (t 9 nil "TLS1.3" "HELLO none localhost
"))
(("chain" checked) (t 9 nil "TLS1.3" "HELLO none localhost
"))
(("incomplete" checked) ((error (error "Certificate validation failed localhost, verification code 42")) 9 (:unknown-ca :invalid) "TLS1.3" nil))
(("expired" checked) ((error (error "Certificate validation failed localhost, verification code 402")) 9 (:expired :invalid) "TLS1.3" nil))
(("future" checked) ((error (error "Certificate validation failed localhost, verification code 202")) 9 (:not-activated :invalid) "TLS1.3" nil))
(("other" checked) ((error (error "The x509 certificate does not match \"localhost\"")) 9 (:no-host-match) "TLS1.3" nil))
(("alone" checked) ((error (error "Certificate validation failed localhost, verification code 42")) 9 (:unknown-ca :invalid) "TLS1.3" nil))
(("revoked" checked) (t 9 nil "TLS1.3" "HELLO none localhost
"))
(("old" checked) (t 9 nil "TLS1.1" "HELLO none localhost
"))
(("client" checked) (t 9 nil "TLS1.3" ""))
(("good" unchecked) (t 9 nil "TLS1.3" "HELLO none localhost
"))
(("incomplete" unchecked) (t 9 (:unknown-ca :invalid) "TLS1.3" "HELLO none localhost
"))
(("expired" unchecked) (t 9 (:expired :invalid) "TLS1.3" "HELLO none localhost
"))
(("future" unchecked) (t 9 (:not-activated :invalid) "TLS1.3" "HELLO none localhost
"))
(("other" unchecked) (t 9 (:no-host-match) "TLS1.3" "HELLO none localhost
"))
(("alone" unchecked) (t 9 (:self-signed :unknown-ca :invalid) "TLS1.3" "HELLO none localhost
"))
(("expired" trustfiles) ((error (error "Certificate validation failed localhost, verification code 402")) 9 (:expired :invalid) "TLS1.3" nil))
(("expired" hostname) (t 9 (:expired :invalid) "TLS1.3" "HELLO none localhost
"))
(("other" trustfiles) (t 9 (:no-host-match) "TLS1.3" "HELLO none localhost
"))
(("other" hostname) ((error (error "The x509 certificate does not match \"localhost\"")) 9 (:no-host-match) "TLS1.3" nil))
(no-trust ((error (error "Certificate validation failed localhost, verification code 42")) 9 (:unknown-ca :invalid) "TLS1.3" nil))
(no-trust-unchecked (t 9 (:unknown-ca :invalid) "TLS1.3" "HELLO none localhost
"))
(crl ((error (error "Certificate validation failed localhost, verification code 22")) 9 (:revoked :invalid) "TLS1.3" nil))
(crl-good (t 9 nil "TLS1.3" "HELLO none localhost
"))
(crl-unchecked (t 9 (:revoked :invalid) "TLS1.3" "HELLO none localhost
"))
(address (t 9 nil "TLS1.3" "HELLO none None
"))
(address-wrong ((error (error "The x509 certificate does not match \"127.0.0.2\"")) 9 (:no-host-match) "TLS1.3" nil))
(name-with-nul (t 9 nil "TLS1.3" "HELLO none localhost
"))
(name-with-nul-wrong ((error (error "The x509 certificate does not match \"evil.example\"")) 9 (:no-host-match) "TLS1.3" nil))
(verify-error-bad ((error (error "gnutls-boot: invalid :verify_error parameter (not a list)")) 9 nil "TLS1.3" nil))
(loglevel (t 9 nil "TLS1.3" "HELLO none localhost
"))
(keylist (t 9 nil "TLS1.3" "HELLO client localhost
"))
(keylist-password (t 9 nil "TLS1.3" "HELLO client localhost
"))
(keylist-password-wrong (-24 1 nil nil nil))
(keylist-mismatch (-60 1 nil nil nil))
(old-allowed (t 9 nil "TLS1.1" "HELLO none localhost
"))
(version-conflict (-12 8 nil nil nil))
("cut-handshake" (-9 8 nil nil nil))
((nowait "cut-handshake") (failed nil nil))
("close-first" (-110 8 nil nil nil))
((nowait "close-first") (failed nil nil))
("clear-text" (-15 8 nil nil nil))
((nowait "clear-text") (failed nil nil))
((nowait ("good" checked)) (open nil "HELLO none localhost
"))
((nowait ("chain" checked)) (open nil "HELLO none localhost
"))
((nowait ("incomplete" checked)) (failed nil nil))
((nowait ("expired" checked)) (failed nil nil))
((nowait ("other" checked)) (failed nil nil))
((nowait ("alone" checked)) (failed nil nil))
((nowait ("expired" unchecked)) (failed nil nil))
((nowait ("other" unchecked)) (failed nil nil))
("127.0.0.1" t nil)
((nowait ("good" accepted)) (open nil "HELLO none localhost
"))
("127.0.0.1" t (:expired :invalid))
((nowait ("expired" accepted)) (open (:expired :invalid) "HELLO none localhost
"))
("127.0.0.1" t (:no-host-match))
((nowait ("other" accepted)) (open (:no-host-match) "HELLO none localhost
"))
(("size" nil) (65 "9b7ae5acf75b8cc3ad48b20a87297aa1a38210489505d87abd1123ef96afee27
"))
(("size" t) (65 "9b7ae5acf75b8cc3ad48b20a87297aa1a38210489505d87abd1123ef96afee27
"))
(("big" nil) (1000000 "2c030d49ec131bfbbb446ad21e7a2f12cdb4f2f4f3fda3ac709dd2e68a4646c7"))
(("big" t) (1000000 "2c030d49ec131bfbbb446ad21e7a2f12cdb4f2f4f3fda3ac709dd2e68a4646c7"))
(("cut" nil) (9 "complete
"))
(("cut" t) (9 "complete
"))
(("abrupt" nil) (9 "complete
"))
(("abrupt" t) (9 "complete
"))
((negotiate "good" nil) 9)
((negotiate "good" t) 9)
((negotiate "expired" nil) 9)
((negotiate "expired" t) (error (error "Certificate validation failed localhost, verification code 402")))
(t nil)
((nsm "good") nil)
(nil ((conditions (:unknown-ca :invalid :verify-cert))))
((nsm "incomplete") nil)
(nil ((conditions (:expired :invalid :verify-cert))))
((nsm "expired") nil)
(nil ((conditions (:not-activated :invalid :verify-cert))))
((nsm "future") nil)
(nil ((conditions (:no-host-match :verify-cert))))
((nsm "other") nil)
(nil ((conditions (:self-signed :unknown-ca :invalid :verify-cert))))
((nsm "alone") nil)
(nil ((conditions (:version :ecdsa-cbc-cipher))))
((nsm "old") nil)
