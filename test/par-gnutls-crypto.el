;;; par-gnutls-crypto.el --- GnuTLS algorithms, errors, certificates -*- lexical-binding: t; -*-

(defun par-gnutls--hex (string)
  (and (stringp string)
       (list (multibyte-string-p string)
             (mapconcat (lambda (byte) (format "%02x" byte)) string ""))))

(defmacro par-gnutls--try (label &rest body)
  (declare (indent 1))
  `(progn
     (prin1 (list ,label (condition-case err (progn ,@body) (error (list 'error err)))))
     (terpri)))

;; Descriptions.
(par-gnutls--try 'available (gnutls-available-p))
(par-gnutls--try 'ciphers (gnutls-ciphers))
(par-gnutls--try 'macs (gnutls-macs))
(par-gnutls--try 'digests (gnutls-digests))

;; Digests and MACs: all of them, then the ways to name one.
(dolist (digest (gnutls-digests))
  (par-gnutls--try (car digest)
    (list (par-gnutls--hex (gnutls-hash-digest (car digest) "abc"))
          (par-gnutls--hex (gnutls-hash-digest (cdr digest) "")))))
(dolist (mac (gnutls-macs))
  (par-gnutls--try (car mac)
    (par-gnutls--hex
     (gnutls-hash-mac (car mac)
                      (make-string (plist-get (cdr mac) :mac-algorithm-keysize) ?k)
                      "message"))))
(par-gnutls--try 'by-string (par-gnutls--hex (gnutls-hash-digest "SHA256" "abc")))
(par-gnutls--try 'by-number (par-gnutls--hex (gnutls-hash-digest 6 "abc")))
(par-gnutls--try 'range (par-gnutls--hex (gnutls-hash-digest 'SHA256 '("xabcx" 1 4))))
(par-gnutls--try 'range-negative (par-gnutls--hex (gnutls-hash-digest 'SHA256 '("xabcx" 1 -1))))
(par-gnutls--try 'range-bad (gnutls-hash-digest 'SHA256 '("abc" 2 9)))
(par-gnutls--try 'range-type (gnutls-hash-digest 'SHA256 '("abc" x)))
(par-gnutls--try 'multibyte (par-gnutls--hex (gnutls-hash-digest 'SHA256 "日本語")))
(par-gnutls--try 'coding (par-gnutls--hex (gnutls-hash-digest 'SHA256 '("日本語" nil nil euc-jp))))
(par-gnutls--try 'coding-bad (gnutls-hash-digest 'SHA256 '("日本語" nil nil no-such)))
(par-gnutls--try 'coding-noerror (par-gnutls--hex (gnutls-hash-digest 'SHA256 '("abc" nil nil no-such t))))
(par-gnutls--try 'buffer
  (with-temp-buffer
    (insert "one 日本 two")
    (list (par-gnutls--hex (gnutls-hash-digest 'SHA256 (current-buffer)))
          (par-gnutls--hex (gnutls-hash-digest 'SHA256 (list (current-buffer) 5 7 'utf-8)))
          (par-gnutls--hex (gnutls-hash-digest 'SHA256 (list (current-buffer) 7 5 'utf-8)))
          (condition-case err (gnutls-hash-digest 'SHA256 (list (current-buffer) 5 700))
            (error err)))))
(par-gnutls--try 'digest-unknown (gnutls-hash-digest 'NOPE "abc"))
(par-gnutls--try 'digest-unknown-string (gnutls-hash-digest "NOPE" "abc"))
(par-gnutls--try 'digest-nil (gnutls-hash-digest nil "abc"))
(par-gnutls--try 'digest-number (gnutls-hash-digest 9999 "abc"))
(par-gnutls--try 'digest-negative (gnutls-hash-digest -1 "abc"))
(par-gnutls--try 'digest-plist (gnutls-hash-digest '(:x 1) "abc"))
(par-gnutls--try 'digest-input (gnutls-hash-digest 'SHA256 'abc))
(par-gnutls--try 'digest-input-list (gnutls-hash-digest 'SHA256 '(abc)))
(par-gnutls--try 'digest-input-nil (gnutls-hash-digest 'SHA256 '(nil)))
(par-gnutls--try 'digest-input-nested (gnutls-hash-digest 'SHA256 '((a b))))
(par-gnutls--try 'digest-order (gnutls-hash-digest 'NOPE nil))
(par-gnutls--try 'mac-unknown (gnutls-hash-mac 'NOPE (copy-sequence "k") "abc"))
(par-gnutls--try 'mac-input (gnutls-hash-mac 'SHA256 3 4))
(par-gnutls--try 'mac-key (gnutls-hash-mac 'SHA256 3 "abc"))
(par-gnutls--try 'mac-wipe
  (let ((key (copy-sequence "secret")))
    (gnutls-hash-mac 'SHA256 key "abc")
    (par-gnutls--hex key)))
(par-gnutls--try 'mac-key-range
  (par-gnutls--hex (gnutls-hash-mac 'SHA256 (list (copy-sequence "xkeyx") 1 4) "abc")))

;; Ciphers.
(dolist (cipher (gnutls-ciphers))
  (par-gnutls--try (car cipher)
    (let* ((plist (cdr cipher))
           (key (lambda () (make-string (plist-get plist :cipher-keysize) ?K)))
           (iv (make-string (plist-get plist :cipher-ivsize) ?I))
           (input (make-string (* 4 (max 16 (plist-get plist :cipher-blocksize))) ?p))
           (auth (and (plist-get plist :cipher-aead-capable) "header"))
           (secret (gnutls-symmetric-encrypt (car cipher) (funcall key) iv input auth))
           (clear (gnutls-symmetric-decrypt (car cipher) (funcall key) (cadr secret)
                                            (car secret) auth)))
      (list (par-gnutls--hex (car secret)) (cadr secret) (equal (car clear) input)))))
(defun par-gnutls--key (size) (make-string size ?K))
(par-gnutls--try 'aead-tampered
  (let ((secret (car (gnutls-symmetric-encrypt 'AES-128-GCM (par-gnutls--key 16)
                                               (make-string 12 ?I) "text" "auth"))))
    (gnutls-symmetric-decrypt 'AES-128-GCM (par-gnutls--key 16) (make-string 12 ?I)
                              secret "other")))
(par-gnutls--try 'aead-short
  (gnutls-symmetric-decrypt 'AES-128-GCM (par-gnutls--key 16) (make-string 12 ?I) "x"))
(par-gnutls--try 'aead-empty
  (par-gnutls--hex (car (gnutls-symmetric-encrypt 'AES-128-GCM (par-gnutls--key 16)
                                                  (make-string 12 ?I) ""))))
(par-gnutls--try 'aead-auth
  (gnutls-symmetric-encrypt 'AES-128-GCM (par-gnutls--key 16) (make-string 12 ?I) "x" 5))
(par-gnutls--try 'iv-auto
  (let ((result (gnutls-symmetric-encrypt 'AES-128-CBC (par-gnutls--key 16)
                                          '(iv-auto 16) (make-string 16 ?t))))
    (list (length (cadr result))
          (car (gnutls-symmetric-decrypt 'AES-128-CBC (par-gnutls--key 16)
                                         (cadr result) (car result))))))
(par-gnutls--try 'iv-auto-bad
  (gnutls-symmetric-encrypt 'AES-128-CBC (par-gnutls--key 16) '(iv-auto) "x"))
(par-gnutls--try 'key-size
  (gnutls-symmetric-encrypt 'AES-128-CBC "short" (make-string 16 ?I) (make-string 16 ?t)))
(par-gnutls--try 'iv-size
  (gnutls-symmetric-decrypt 'AES-128-CBC (par-gnutls--key 16) "iv" (make-string 16 ?t)))
(par-gnutls--try 'block-size
  (gnutls-symmetric-encrypt 'AES-128-CBC (par-gnutls--key 16) (make-string 16 ?I) "text"))
(par-gnutls--try 'cipher-unknown (gnutls-symmetric-encrypt 'NOPE "k" "i" "t"))
(par-gnutls--try 'cipher-number (gnutls-symmetric-encrypt 9999 "k" "i" "t"))
(par-gnutls--try 'cipher-types
  (list (condition-case err (gnutls-symmetric-encrypt 'NOPE 1 2 3) (error err))
        (condition-case err (gnutls-symmetric-encrypt 'NOPE "k" 2 3) (error err))
        (condition-case err (gnutls-symmetric-encrypt 'NOPE "k" 2 "t") (error err))))
(par-gnutls--try 'cipher-wipe
  (let ((key (par-gnutls--key 16)) (bad (par-gnutls--key 16)))
    (gnutls-symmetric-encrypt 'AES-128-CBC key (make-string 16 ?I) (make-string 16 ?t))
    (condition-case nil
        (gnutls-symmetric-encrypt 'AES-128-CBC bad (make-string 16 ?I) "t")
      (error nil))
    (list (par-gnutls--hex key) (par-gnutls--hex bad))))
(par-gnutls--try 'cipher-ranges
  (par-gnutls--hex
   (car (gnutls-symmetric-encrypt
         'AES-128-CBC (list (concat (make-string 4 ?a) (make-string 16 ?b)) 4)
         (list (concat (make-string 3 ?c) (make-string 16 ?d)) 3)
         (list (concat (make-string 5 ?e) (make-string 16 ?f)) 5)))))

;; Error codes.
(dolist (value '(t nil 0 1 -1 -9 -10 -16 -28 -52 -53 -110 -65500 1.5 "x"
                   99999999999 -99999999999
                   gnutls-e-again gnutls-e-interrupted gnutls-e-invalid-session
                   gnutls-e-not-ready-for-handshake no-such-code))
  (par-gnutls--try value
    (list (gnutls-errorp value)
          (condition-case err (gnutls-error-fatalp value) (error err))
          (gnutls-error-string value))))
(put 'par-gnutls-float 'gnutls-code 2.5)
(par-gnutls--try 'float-code
  (list (gnutls-error-string 'par-gnutls-float) (gnutls-error-fatalp 'par-gnutls-float)))
(par-gnutls--try 'describe
  (mapcar #'gnutls-peer-status-warning-describe
          '(:invalid :revoked :self-signed :unknown-ca :not-ca :insecure
            :not-activated :expired :no-host-match :signature-failure
            :revocation-data-superseded :revocation-data-issued-in-future
            :signer-constraints-failure :purpose-mismatch :missing-ocsp-status
            :invalid-ocsp-status nil :other)))
(par-gnutls--try 'describe-type (gnutls-peer-status-warning-describe "x"))
(par-gnutls--try 'format-type (gnutls-format-certificate nil))
(par-gnutls--try 'format-bad (gnutls-format-certificate "invalid PEM"))
(par-gnutls--try 'format-body
  (gnutls-format-certificate
   "-----BEGIN CERTIFICATE-----\nAAAA\n-----END CERTIFICATE-----\n"))

;; Processes without TLS.
(dolist (function '(gnutls-get-initstage gnutls-deinit gnutls-peer-status))
  (par-gnutls--try function (funcall function "no process")))
(par-gnutls--try 'boot-process (gnutls-boot nil nil nil))
(par-gnutls--try 'bye-process (gnutls-bye nil nil))
(par-gnutls--try 'asynchronous-process (gnutls-asynchronous-parameters 1 nil))
(let ((process (make-pipe-process :name "par-gnutls" :buffer nil)))
  (par-gnutls--try 'asynchronous (gnutls-asynchronous-parameters process '(x)))
  (par-gnutls--try 'boot-type (gnutls-boot process "x" nil))
  (par-gnutls--try 'boot-list (gnutls-boot process 'gnutls-anon 'x))
  (par-gnutls--try 'boot-credential (gnutls-boot process 'other '(:hostname "a")))
  (par-gnutls--try 'boot-hostname (gnutls-boot process 'gnutls-x509pki nil))
  (dolist (parameters
           '((:hostname "a")
             (:hostname "a" :priority "NO-SUCH-PRIORITY")
             (:hostname "a" :trustfiles ("/no/such/file"))
             (:hostname "a" :trustfiles (x))
             (:hostname "a" :crlfiles ("/no/such/file"))
             (:hostname "a" :crlfiles (x))
             (:hostname "a" :keylist (("/no/such/key" "/no/such/certificate")))
             (:hostname "a" :keylist (("/no/such/key" "/no/such/certificate"))
              :pass "p" :flags (GNUTLS_PKCS_PLAIN other))
             (:hostname "a" :keylist ((x "/no/such/certificate")))
             (:hostname "a" :keylist (("/no/such/key" x)))
             (:hostname "a" :min-prime-bits 256 :verify-flags -5)))
    (par-gnutls--try parameters
      (list (condition-case err (gnutls-boot process 'gnutls-x509pki parameters)
              (error err))
            (gnutls-get-initstage process)
            (gnutls-peer-status process)
            (gnutls-deinit process)
            (gnutls-get-initstage process))))
  (par-gnutls--try 'anon
    (list (gnutls-boot process 'gnutls-anon '(:hostname "a" :priority "NORMAL:+ANON-ECDH"))
          (gnutls-get-initstage process)))
  (delete-process process))

;;; par-gnutls-crypto.el ends here
